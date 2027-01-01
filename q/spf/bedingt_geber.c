// Der Importeur im Teilprogramm eines Moduls (k/module-parameters.md, Abschnitt 5.2)
//
// Eine Konstante oder ein `#wenn` in einem Modul mit Typparametern läuft, während der Importeur gerade erst seine
// Deklarationen registriert: die Rümpfe der Methoden eines übergebenen Typs sind noch ungeprüft. Ruft der Ausdruck
// eine davon, scheitert der erste Lauf an `SENKER_MELDUNG_OHNE_RUMPF`. Erst dann entsteht der Importeur ein zweites
// Mal, als kleines Modul im Speicher des Teilprogramms: die übergebenen Typen samt ihren `impl` und allem, was deren
// Rümpfe nennen, neu eingelesen und ganz geprüft. Der zweite Lauf bekommt die Typen von dort.
//
// Ein Rumpf darf das Modul benutzen, das den Typ erst bekommt. Hier gibt es dieses Modul noch nicht: solche Methoden
// bleiben ohne Rumpf und halten mit einer eigenen Meldung an, wenn sie doch gerufen werden. Ebenso alle, deren Rumpf
// sich nicht prüfen lässt; den Fehler darin meldet der Importeur später selbst.
//
// Geprüft wird nur, was dem Namen nach gerufen wird. Ein Ruf ohne Namen (`für`, `==`) oder aus einem anderen Modul
// fällt erst beim Ausführen auf; dann kommt der Rumpf dazu, und der Lauf beginnt neu. Rümpfe nennen oft weitere Module,
// deren Konstanten wieder einen Importeur brauchen: ohne diese Auswahl und ohne `geber_werte` wüchse das mit jedem
// Modul auf ein Vielfaches.
//
// Genauso geht es einem abhängigen `#wenn` in einer generischen Routine: es kennt die Typen der Ausprägung, aber nicht
// ihre `impl`. Hier entsteht der Aufrufer neu, und seine Typen treten an die Stelle der gebundenen (BED_auftrag_t).
//
// Wird von bedingt.c eingebunden.

static SEM_datentyp_t* anpassen_typ_übernehmen(SEM_t* semantik, const SPF_teilprogramm_t* t, SEM_datentyp_t* dt);
static w32 anpassen_ist_parameter(const SEM_symbol_t* symbol);

typedef struct BED_rumpf_t
{
    const SPF_syntax_t* datei;
    const SYN_knoten_t* rumpf;
    BIS_text_t name;
    BIS_text_t grund; // warum es ihn hier nicht gibt; leer: er wird geprüft oder ist nicht gefragt
    BIS_text_t kennung; // Datei und Stelle
    w32 gefragt; // etwas ruft eine Methode dieses Namens
    // Was für ihn in den Abschluss kam
    n64 von;
    n64 bis;
} BED_rumpf_t;

// Wessen Typen das Teilprogramm braucht, und wohin sie kommen
typedef struct BED_auftrag_t
{
    SEM_t* geber;
    // Typen, die er einem Modul übergibt, und die Anweisungen dieses Moduls; oder NULL
    SYN_knoten_t* argumente;
    BIS_Feld(SYN_knoten_t*) anweisungen;
    // Typen, mit denen er eine generische Routine ausprägt, oder NULL; in `ersetzt` stehen dafür die neuen
    const SEM_zone_t* bindungen;
    SEM_zone_t* ersetzt;
    SPF_modul_speicher_t* seine_module;
    g32 tiefe;
    n64 behalten; // so viele Module im Speicher gehören schon einem anderen Aufbau
    w32 leer;     // er hat zu diesen Typen nichts beizutragen
} BED_auftrag_t;

struct BED_rümpfe_t
{
    const SEM_t* geber;
    BIS_SegmentFeld(BED_rumpf_t) liste;
};

static BIS_text_t
bed_erster_name(const SYN_knoten_t* dekl)
{
    const SYN_knoten_t* name = bis_feld_zgr_element(dekl->deklaration->namen, 0);
    return name->ausdruck->bezeichner.wert;
}

// Was hinter dem letzten `trenner` steht
static BIS_text_t
bed_text_ab_letztem(BED_t* b, BIS_text_t text, char trenner)
{
    g64 i = (g64)text.größe;
    while (i > 0 && text.daten[i - 1] != trenner)
    {
        i -= 1;
    }
    return i > 0 ? sem_text_kopieren(b->speicher, text.daten + i, (g64)text.größe - i) : text;
}

// `Punkt/Wert`, wie die Methode im Quelltext heißt
static BIS_text_t
bed_methode_name(BED_t* b, const SPF_syntax_t* datei, const SYN_knoten_t* impl, const SYN_knoten_t* methode)
{
    BIS_text_t erg = bis_text("");
    const SYN_knoten_t* ziel = impl->deklaration->impl.ziel_spez;
    for (g32 i = bed_glied_ab(datei, ziel->spanne.von.versatz); i < bis_feld_anzahl(datei->glieder)
            && bed_glied(datei, i)->spanne.von.versatz < ziel->spanne.bis.versatz; ++i)
    {
        erg = sem_texte_verbinden(b->speicher, erg, bed_glied(datei, i)->text);
    }
    erg = erg.größe > 0 ? sem_texte_verbinden(b->speicher, erg, bis_text("/")) : erg;
    return sem_texte_verbinden(b->speicher, erg, bed_erster_name(methode));
}

static SYN_knoten_t*
bed_methode_routine(SYN_knoten_t* methode)
{
    SYN_knoten_t* dekl = bed_deklaration(methode);
    dekl = dekl != NULL ? dekl : methode;
    SYN_knoten_t* routine = dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE ? dekl->deklaration->routine.ausdruck : NULL;
    return routine != NULL && routine->art == AST_KNOTEN_AUSDRUCK_ROUTINE && Anweisung_Gültig(routine->ausdruck->routine.rumpf)
        ? routine : NULL;
}

static BIS_text_t
bed_rumpf_kennung(BED_t* b, const SPF_syntax_t* datei, const SYN_knoten_t* rumpf)
{
    char puffer[32];
    n32 streuwert = 2166136261u; // FNV-1a: Meldungen eines `#!` sind auf 512 Bytes begrenzt, ein Pfad passte nicht immer
    for (g64 i = 0; i < (g64)datei->quelle.größe; ++i)
    {
        streuwert = (streuwert ^ (n8)datei->quelle.daten[i]) * 16777619u;
    }
    int n = snprintf(puffer, sizeof(puffer), " (%08x-%d)", (unsigned)streuwert, (int)rumpf->spanne.von.versatz);
    return sem_text_kopieren(b->speicher, puffer, (g64)n);
}

// Alle Namen hinter '/': Methoden, Felder, Fälle
static void
bed_gerufene_merken(BED_t* b, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    g32 anzahl = bis_feld_anzahl(datei->glieder);
    for (g32 i = anfang; i + 1 < ende && i + 1 < anzahl; ++i)
    {
        const SPF_glied_t* name = bed_glied(datei, i + 1);
        if (bed_glied(datei, i)->art == SPF_GLIED_PISA && name->art == SPF_GLIED_BEZEICHNER
            && !bed_text_enthalten(&b->ruf->namen, name->text))
        {
            bis_sf_hinzufügen(b->speicher, &b->ruf->namen, name->text);
        }
    }
}

static BED_rumpf_t*
bed_rumpf_suchen(BED_rümpfe_t* rümpfe, const SPF_syntax_t* datei, const SYN_knoten_t* rumpf)
{
    for (n64 i = 0; i < bis_sf_anzahl(&rümpfe->liste); ++i)
    {
        BED_rumpf_t* r = bis_sf_element(&rümpfe->liste, i);
        if (r->datei == datei && r->rumpf->spanne.von.versatz == rumpf->spanne.von.versatz)
        {
            return r;
        }
    }
    return NULL;
}

// Die Namen eines `impl` ohne die seiner Rümpfe; die werden vorgemerkt
static void
bed_impl_aufnehmen(BED_t* b, BED_abschluss_t* a, SYN_knoten_t* knoten)
{
    const SPF_syntax_t* datei = knoten->herkunft;
    BIS_Feld(SYN_knoten_t*) methoden = bed_deklaration(knoten)->deklaration->impl.methoden;
    g32 ab = knoten->glied_anfang;
    for (g32 i = 0; i < bis_feld_anzahl(methoden); ++i)
    {
        SYN_knoten_t* methode = bis_feld_zgr_element(methoden, i);
        SYN_knoten_t* routine = bed_methode_routine(methode);
        if (routine == NULL)
        {
            continue;
        }
        const SYN_knoten_t* rumpf = routine->ausdruck->routine.rumpf;
        g32 von = bed_glied_ab(datei, rumpf->spanne.von.versatz);
        g32 bis = bed_glied_ab(datei, rumpf->spanne.bis.versatz);
        if (von < ab || bis > knoten->glied_ende)
        {
            continue; // aus eingefügtem Code: sein Text zählt ganz
        }
        bed_namen_sammeln_ab(b, &a->namen, datei, ab, von, knoten->glied_anfang, false);
        bed_eingefügte_namen_sammeln(b, &a->namen, datei, ab, von, false);
        ab = bis;
        if (bed_rumpf_suchen(b->rümpfe, datei, rumpf) == NULL)
        {
            SYN_knoten_t* dekl = bed_deklaration(methode) != NULL ? bed_deklaration(methode) : methode;
            BED_rumpf_t neu = { .datei = datei, .rumpf = rumpf, .grund = bis_text(""),
                .kennung = bed_rumpf_kennung(b, datei, rumpf),
                .name = bed_methode_name(b, datei, bed_deklaration(knoten), dekl) };
            bis_sf_hinzufügen(b->speicher, &b->rümpfe->liste, neu);
        }
    }
    bed_namen_sammeln_ab(b, &a->namen, datei, ab, knoten->glied_ende, knoten->glied_anfang, false);
    bed_eingefügte_namen_sammeln(b, &a->namen, datei, ab, knoten->glied_ende, false);
}

// Der Import, der gerade auf Typen des Importeurs wartet und `name` heißt
static w32
bed_ist_wartender_import(const SEM_t* geber, BIS_text_t name)
{
    for (n64 i = 0; i < bis_sf_anzahl(&geber->späte_importe); ++i)
    {
        const SEM_später_import_t* import = bis_sf_element(&geber->späte_importe, i);
        if ((import->läuft || import->gesperrt) && import->name.größe > 0 && bis_text_ist_gleich(import->name, name))
        {
            return true;
        }
    }
    return false;
}

// `mit`, `#umgebung` und `#import` ohne Namen kommen ungefragt in den Abschluss, außer sie brauchen das Modul, das es
// noch nicht gibt
static w32
bed_wartet_auf_import(BED_t* b, const SYN_knoten_t* knoten)
{
    if (b->rümpfe == NULL || knoten->herkunft == NULL)
    {
        return false;
    }
    const SEM_t* geber = b->rümpfe->geber;
    for (n64 i = 0; knoten->art == AST_KNOTEN_ANWEISUNG_IMPORT && i < bis_sf_anzahl(&geber->späte_importe); ++i)
    {
        const SEM_später_import_t* import = bis_sf_element(&geber->späte_importe, i);
        if ((import->läuft || import->gesperrt) && import->anweisung->herkunft == knoten->herkunft
            && import->anweisung->glied_anfang == knoten->glied_anfang)
        {
            return true;
        }
    }
    for (g32 g = knoten->glied_anfang; g < knoten->glied_ende && g < bis_feld_anzahl(knoten->herkunft->glieder); ++g)
    {
        const SPF_glied_t* glied = bed_glied(knoten->herkunft, g);
        if (glied->art == SPF_GLIED_BEZEICHNER && (g == 0 || bed_glied(knoten->herkunft, g - 1)->art != SPF_GLIED_PISA)
            && bed_ist_wartender_import(geber, glied->text))
        {
            return true;
        }
    }
    return false;
}

#define BED_SF_KÜRZEN(FELD, ANZAHL)                \
    while (bis_sf_anzahl(FELD) > (ANZAHL))         \
    {                                              \
        bis_sf_entfernen_ende(FELD);               \
    }

// Der erste Name ab `ab`, der ein wartendes Modul nennt, sonst leer
static BIS_text_t
bed_wartender_name(const SEM_t* geber, BED_abschluss_t* a, n64 ab)
{
    for (n64 i = ab; i < bis_sf_anzahl(&a->namen); ++i)
    {
        BED_name_t name = bis_sf_wert(&a->namen, i);
        if (!name.nur_impl && bed_ist_wartender_import(geber, name.name))
        {
            return name.name;
        }
    }
    return bis_text("");
}

static BIS_text_t
bed_rumpf_grund(BED_t* b, const BED_rumpf_t* r, const char* format, BIS_text_t was)
{
    char puffer[512];
    int n = snprintf(puffer, sizeof(puffer), format,
        (int)r->name.größe, r->name.daten, (int)(was.größe < 300 ? was.größe : 300), was.daten);
    return sem_text_kopieren(b->speicher, puffer, (g64)(n < (int)sizeof(puffer) ? n : (int)sizeof(puffer) - 1));
}

// Unter welchen Namen findet `geber` den Typ? Ein Typ aus einem Modul kommt mit dessen `#import`. false: er kennt ihn nicht
static w32
bed_typ_namen_sammeln(BED_t* b, const SEM_t* geber, SEM_datentyp_t* dt, BED_namen_t* namen, g32 tiefe)
{
    if (dt == NULL || tiefe > 32)
    {
        return true;
    }
    w32 kennt = true;
    for (g32 i = 0; dt->generik_vorlage != NULL && i < bis_feld_anzahl(dt->generik_typ_args); ++i)
    {
        kennt = bed_typ_namen_sammeln(
            b, geber, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i), namen, tiefe + 1) && kennt;
    }
    dt = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_ZEIGER: return bed_typ_namen_sammeln(b, geber, dt->zeiger.basis, namen, tiefe + 1);
        case SPF_DATENTYP_ART_FELD: return bed_typ_namen_sammeln(b, geber, dt->feld.basis, namen, tiefe + 1);
        case SPF_DATENTYP_ART_DYN: return bed_typ_namen_sammeln(b, geber, dt->dyn.vertrag, namen, tiefe + 1);
        case SPF_DATENTYP_ART_ROUTINE:
            for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
            {
                kennt = bed_typ_namen_sammeln(b, geber,
                    *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i), namen, tiefe + 1) && kennt;
            }
            for (g32 i = 0; i < sem_routine_rückgaben_anzahl(dt); ++i)
            {
                kennt = bed_typ_namen_sammeln(b, geber, sem_routine_rückgabe(dt, i), namen, tiefe + 1) && kennt;
            }
            return kennt;
        default: break;
    }
    if (dt->deklaration == NULL || dt->symbol == NULL)
    {
        bed_name_merken(b, namen, sem_typ_kurzname(b->speicher, dt), false, false); // eingebaut: seine `impl` stehen hier
        return kennt;
    }
    w32 gefunden = false;
    BIS_text_t kennung = sem_typ_modulkennung(dt);
    w32 eigener = bis_text_ist_gleich(kennung, spf_sem_zone_modulkennung(geber->global));
    for (g32 i = 0; i < bis_feld_anzahl(geber->global->symbole); ++i)
    {
        const SEM_symbol_t* s = spf_sem_zone_symbol(geber->global, i);
        const SYN_knoten_t* dekl = s->knoten != NULL ? bed_deklaration(s->knoten) : NULL;
        dekl = dekl != NULL ? dekl : s->knoten;
        w32 übergeben = !eigener && dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS
            && dekl->deklaration->parameter_gesetzt;
        w32 passt = eigener ? bis_text_ist_gleich(s->name, dt->symbol->name)
            : s->art == SYM_MODUL && s->zone != NULL
                && bis_text_ist_gleich(spf_sem_zone_modulkennung(s->zone), kennung);
        if (passt || übergeben)
        {
            bed_name_merken(b, namen, s->name, false, false);
            gefunden = gefunden || passt || (s->datentyp != NULL && sem_gleiche_deklaration(s->datentyp, dt));
        }
    }
    return kennt && gefunden;
}

// Wessen `impl` gelten für die gebundenen Typen? Prägt ein Teilprogramm die Routine aus, steht es für ihr Modul, und ein
// Typ kann von weiter außen kommen, den dieses nicht kennt
static SEM_t*
bed_aufrufer_wählen(BED_t* b, SEM_t* semantik, SEM_zone_t* bindungen)
{
    for (SEM_t* s = semantik; s != NULL; s = s->aufrufer)
    {
        BED_namen_t namen = {0};
        bis_sf_init(&namen);
        w32 kennt = true;
        for (g32 i = 0; kennt && i < bis_feld_anzahl(bindungen->symbole); ++i)
        {
            SEM_datentyp_t* dt = spf_sem_zone_symbol(bindungen, i)->datentyp;
            kennt = !Datentyp_Gültig(dt) || bed_typ_namen_sammeln(b, s->urbild != NULL ? s->urbild : s, dt, &namen, 0);
        }
        if (kennt)
        {
            return s;
        }
    }
    return semantik;
}

// Was die Typen des Auftrags brauchen, mit jedem Rumpf, für den es schon alles gibt
static w32
bed_geber_abschluss(BED_t* b, BED_abschluss_t* a, BED_auftrag_t* auftrag)
{
    SYN_knoten_t* argumente = auftrag->argumente;
    const SEM_t* geber = b->rümpfe->geber;
    bis_sf_init(&a->namen);
    bis_sf_init(&a->elemente);
    bis_sf_init(&a->lokale);
    BIS_Feld(SYN_knoten_t*) anweisungen = geber->asb->anweisungen;
    if (argumente == NULL && bis_feld_anzahl(anweisungen) == 0)
    {
        auftrag->leer = true;
        return false;
    }
    SPF_auflösung_eintrag_t selbst = {
        .knoten = argumente != NULL ? argumente : bis_feld_zgr_element(anweisungen, 0) };
    a->datei = selbst.knoten->herkunft;
    for (g32 i = 0; argumente != NULL && i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        const SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        if (e->ist_typ)
        {
            bed_namen_sammeln(b, &a->namen, argumente->herkunft, e->glied_anfang, e->glied_ende, false);
        }
    }
    for (g32 i = 0; auftrag->bindungen != NULL && i < bis_feld_anzahl(auftrag->bindungen->symbole); ++i)
    {
        bed_typ_namen_sammeln(b, geber, spf_sem_zone_symbol((SEM_zone_t*)auftrag->bindungen, i)->datentyp, &a->namen, 0);
    }
    if (bed_abschluss_bilden(b, a, &selbst, NULL) != BED_OK || bed_wartender_name(geber, a, 0).größe > 0)
    {
        return false;
    }
    if (argumente == NULL && bis_sf_anzahl(&a->elemente) == 0)
    {
        auftrag->leer = true;
        return false;
    }

    for (n64 i = 0; i < bis_sf_anzahl(&b->rümpfe->liste); ++i)
    {
        BED_rumpf_t* r = bis_sf_element(&b->rümpfe->liste, i);
        r->gefragt = false;
        r->von = r->bis = 0;
    }
    n64 gelesen = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&b->rümpfe->liste); ++i) // Liste und Rufe wachsen dabei
    {
        for (; gelesen < bis_sf_anzahl(&a->elemente); ++gelesen)
        {
            const SYN_knoten_t* k = bis_sf_wert(&a->elemente, gelesen);
            const SYN_knoten_t* dekl = bed_deklaration((SYN_knoten_t*)k);
            if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_IMPL)
            {
                bed_gerufene_merken(b, k->herkunft, k->glied_anfang, k->glied_ende);
            }
        }
        BED_rumpf_t* r = bis_sf_element(&b->rümpfe->liste, i);
        BIS_text_t methode = bed_text_ab_letztem(b, r->name, '/');
        if (r->gefragt || r->grund.größe > 0 || (!bed_text_enthalten(&b->ruf->namen, methode)
                && !bed_text_enthalten(&b->ruf->verlangt, r->kennung)))
        {
            continue;
        }
        r->gefragt = true;
        r->von = r->bis = bis_sf_anzahl(&a->elemente);
        n64 namen = bis_sf_anzahl(&a->namen);
        n64 rümpfe = bis_sf_anzahl(&b->rümpfe->liste);
        g32 von = bed_glied_ab(r->datei, r->rumpf->spanne.von.versatz);
        g32 bis = bed_glied_ab(r->datei, r->rumpf->spanne.bis.versatz);
        // Lokal ist, was die Methode oder ihr `impl` einführt; davor steht keine Einführung, die hier gilt
        bed_namen_sammeln_ab(b, &a->namen, r->datei, von, bis, 0, false);
        bed_eingefügte_namen_sammeln(b, &a->namen, r->datei, von, bis, false);
        BIS_text_t wartet = bed_wartender_name(geber, a, namen);
        w32 fehlt = wartet.größe == 0 && bed_abschluss_bilden(b, a, &selbst, NULL) != BED_OK;
        wartet = wartet.größe > 0 ? wartet : bed_wartender_name(geber, a, namen);
        if (wartet.größe == 0 && !fehlt)
        {
            r->bis = bis_sf_anzahl(&a->elemente);
            bed_gerufene_merken(b, r->datei, von, bis);
            i = UINT64_MAX; // auch frühere können jetzt gerufen sein
            continue;
        }
        r->grund = wartet.größe > 0
            ? bed_rumpf_grund(b, r, "»%.*s« benutzt »%.*s«, und dieses Modul entsteht gerade erst.", wartet)
            : bed_rumpf_grund(b, r, "»%.*s« braucht etwas, das noch nicht feststeht.%.*s", bis_text(""));
        BED_SF_KÜRZEN(&a->namen, namen);
        BED_SF_KÜRZEN(&a->elemente, r->von);
        BED_SF_KÜRZEN(&b->rümpfe->liste, rümpfe);
        a->rufe_elemente = a->rufe_elemente < r->von ? a->rufe_elemente : r->von;
    }
    return true;
}

// Nimmt den Methoden, die hier nicht gehen, den Rumpf
static void
bed_rümpfe_entfernen(BED_t* b, BIS_Feld(SYN_knoten_t*) anweisungen)
{
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        SYN_knoten_t* dekl = bed_deklaration(k);
        for (g32 m = 0; dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPL
                && m < bis_feld_anzahl(dekl->deklaration->impl.methoden); ++m)
        {
            SYN_knoten_t* routine = bed_methode_routine(bis_feld_zgr_element(dekl->deklaration->impl.methoden, m));
            const BED_rumpf_t* r = routine != NULL
                ? bed_rumpf_suchen(b->rümpfe, k->herkunft, routine->ausdruck->routine.rumpf) : NULL;
            if (r != NULL && (r->grund.größe > 0 || !r->gefragt))
            {
                routine->ausdruck->routine.ohne_rumpf = r->grund.größe > 0 ? r->grund
                    : sem_texte_verbinden(b->speicher, bis_text(SENKER_MELDUNG_OHNE_RUMPF), r->kennung);
                routine->ausdruck->routine.rumpf = syn_anweisung_block(
                    b->speicher, r->rumpf->spanne, bis_feld_zgr(b->speicher, sizeof(SYN_knoten_t)));
            }
        }
    }
}

static w32
bed_meldung_liegt_in(const SPF_meldung_t* m, const SPF_spanne_t* spanne)
{
    for (const SPF_spanne_t* s = &m->spanne; s != NULL; s = spf_stelle_eingefügt(&s->von))
    {
        if (bis_text_ist_gleich(spf_stelle_datei(&s->von), spf_stelle_datei(&spanne->von))
            && s->von.versatz >= spanne->von.versatz && s->von.versatz < spanne->bis.versatz)
        {
            return true;
        }
    }
    return false;
}

// Der Text ohne die Einleitung eines gescheiterten `#!`: er steht gleich wieder hinter einer
static BIS_text_t
bed_meldung_kern(const SPF_meldung_t* m)
{
    BIS_text_t text = m->fehler->text;
    BIS_text_t vorn = bis_text(SPF_COMPTIME_FEHLGESCHLAGEN);
    if (text.größe > vorn.größe && memcmp(text.daten, vorn.daten, (size_t)vorn.größe) == 0)
    {
        text.daten += vorn.größe;
        text.größe -= vorn.größe;
        text.länge -= vorn.länge;
    }
    return text;
}

// Welche Rümpfe sind an den Meldungen schuld? Sie entfallen beim nächsten Versuch. `unwahr`: keiner
static w32
bed_fehlerhafte_rümpfe_merken(BED_t* b, BED_abschluss_t* a, const SPF_diagnostik_t* diagnostik)
{
    w32 erg = false;
    BIS_text_t erste = bis_text("");
    for (g32 k = 0; erste.größe == 0 && k < bis_feld_anzahl(diagnostik->meldungen); ++k)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(diagnostik->meldungen, k);
        if (m->fehler != NULL && m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
        {
            erste = bed_meldung_kern(m);
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->rümpfe->liste); ++i)
    {
        BED_rumpf_t* r = bis_sf_element(&b->rümpfe->liste, i);
        for (g32 k = 0; r->gefragt && r->grund.größe == 0 && k < bis_feld_anzahl(diagnostik->meldungen); ++k)
        {
            const SPF_meldung_t* m = bis_feld_zgr_element(diagnostik->meldungen, k);
            // Ein Hinweis nennt den Import, dessen Modul die Fehler hat
            if (m->fehler == NULL || (m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_FEHLER
                    && m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_HINWEIS))
            {
                continue;
            }
            w32 schuld = bed_meldung_liegt_in(m, &r->rumpf->spanne);
            for (n64 e = r->von; e < r->bis && !schuld; ++e)
            {
                schuld = bed_meldung_liegt_in(m, &bis_sf_wert(&a->elemente, e)->spanne);
            }
            if (schuld)
            {
                r->grund = bed_rumpf_grund(b, r, "»%.*s« lässt sich hier nicht prüfen: %.*s",
                    m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER ? bed_meldung_kern(m) : erste);
                erg = true;
            }
        }
    }
    return erg;
}

// --- Aufbau -------------------------------------------------------------------------------------

// Der Import-Stapel endet bei `geber`: was darüber liegt, importiert er nicht selbst
static void
bed_geber_stapel_setzen(BED_t* b, const SEM_t* geber, SPF_modul_speicher_t* module)
{
    BIS_text_t pfad = geber->modul != NULL ? geber->modul->pfad : spf_modul_pfad_kanonisieren(
        b->schöpfer, spf_modul_pfad_normalisieren(b->speicher, geber->asb->dateiname));
    n64 tiefe = bis_sf_anzahl(b->stapel);
    for (n64 i = 0; i < bis_sf_anzahl(b->stapel); ++i)
    {
        BIS_text_t eintrag = bis_sf_wert(b->stapel, i);
        tiefe = bis_text_ist_gleich(eintrag, pfad) ? i + 1 : tiefe;
    }
    bed_stapel_setzen(b, module, tiefe);
}

// Die Typen, die der Importeur übergibt, sind im Teilprogramm die aus seinem zweiten Aufbau
static void
bed_geber_typen_einsetzen(BED_t* b, SEM_t* geber, SYN_knoten_t* argumente, BIS_Feld(SYN_knoten_t*) anweisungen)
{
    BIS_feld_t liste = argumente->ausdruck->kompositum.eigenschaften;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* dekl = bed_deklaration(bis_feld_zgr_element(anweisungen, i));
        if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_TYP_ALIAS || !dekl->deklaration->parameter_gesetzt)
        {
            continue;
        }
        BIS_text_t name = bed_erster_name(dekl);
        for (g32 k = 0; k < bis_feld_anzahl(liste); ++k)
        {
            const SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(liste, k);
            if (!e->ist_typ || !bis_text_ist_gleich(e->name, name))
            {
                continue;
            }
            SYN_knoten_t* spez = sem_ausdruck_als_typ(b->speicher, syn_knoten_klonen(b->speicher, e->ausdruck));
            SEM_datentyp_t* typ = sem_spezifizierung_analysieren(b->speicher, geber, spez);
            if (!Datentyp_Gültig(typ))
            {
                continue;
            }
            sem_datentyp_abschließen(b->speicher, geber, typ->symbol, typ, false);
            if (typ->generik_vorlage != NULL)
            {
                sem_impl_für_typ_instanziieren(b->speicher, geber, typ);
            }
            dekl->deklaration->parameter_typ = typ;
        }
    }
}

// Ebenso die, mit denen er eine generische Routine ausprägt. Was er nicht kennt, etwa ein lokaler Typ, bleibt
static void
bed_geber_bindungen_einsetzen(BED_t* b, SEM_t* neu, const BED_auftrag_t* auftrag, SPF_modul_speicher_t* module)
{
    SPF_teilprogramm_t zurück = { .semantik = auftrag->geber, .module = auftrag->seine_module, .haupt = neu,
        .haupt_module = module, .spanne = spf_spanne(), .mit_typgebern = true };
    for (g32 i = 0; i < bis_feld_anzahl(auftrag->bindungen->symbole); ++i)
    {
        SEM_datentyp_t* alt = spf_sem_zone_symbol((SEM_zone_t*)auftrag->bindungen, i)->datentyp;
        SEM_datentyp_t* typ = Datentyp_Gültig(alt) ? anpassen_typ_übernehmen(neu, &zurück, alt) : NULL;
        if (typ == NULL || !Datentyp_Gültig(typ) || typ == alt)
        {
            continue;
        }
        if (typ->symbol != NULL)
        {
            sem_datentyp_abschließen(b->speicher, neu, typ->symbol, typ, false);
        }
        if (typ->generik_vorlage != NULL)
        {
            sem_impl_für_typ_instanziieren(b->speicher, neu, typ);
        }
        spf_sem_zone_symbol(auftrag->ersetzt, i)->datentyp = typ;
    }
}

// Im Speicher bleiben nur die ersten `anzahl` Module, ohne die eines früheren Versuchs
static void
bed_module_zurücksetzen(BED_t* b, SPF_modul_speicher_t* module, n64 anzahl)
{
    if (anzahl == 0)
    {
        struct SPF_teilprogramm_t* teil = module->teilprogramm;
        bed_vorratsstand_zurückgeben(module);
        spf_modul_speicher_init(b->speicher, module);
        module->teilprogramm = teil;
        module->geber_werte = b->ruf->werte;
        return;
    }
    BED_SF_KÜRZEN(&module->module, anzahl);
    module->nach_pfad = bis_tabelle_erstellen(b->speicher);
    bis_tabelle_init(b->speicher, module->nach_pfad, 32);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_modul_t* m = bis_sf_element(&module->module, i);
        bis_tabelle_setzen(b->speicher, module->nach_pfad, m->schlüssel, m->ersatz != NULL ? m->ersatz : m);
    }
}

// Übergibt der Importeur in diesen Anweisungen Typen?
static w32
bed_hat_übergebene_typen(BIS_Feld(SYN_knoten_t*) anweisungen)
{
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        const SYN_knoten_t* dekl = bed_deklaration(bis_feld_zgr_element(anweisungen, i));
        if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS && dekl->deklaration->parameter_gesetzt)
        {
            return true;
        }
    }
    return false;
}

static SPF_modul_t* bed_geber_bauen(BED_t* b, BED_auftrag_t* auftrag, SPF_modul_speicher_t* module);

// Ein Versuch; danach nennen die Meldungen von `sem`, was nicht ging
static SPF_modul_t*
bed_geber_versuchen(
    BED_t* b, BED_abschluss_t* a, const BED_auftrag_t* auftrag, SPF_modul_speicher_t* module, SEM_t** erg)
{
    BIS_speicher_t* sp = b->speicher;
    const SEM_t* geber = b->rümpfe->geber;

    SYN_asb_t* asb = sp->Anfordern(sp, sizeof(SYN_asb_t));
    *asb = (SYN_asb_t){0};
    asb->dateiname = geber->asb->dateiname;
    asb->geladene = geber->asb->geladene;
    asb->anweisungen = bis_feld_zgr(sp, sizeof(SYN_knoten_t));
    bed_elemente_einlesen(b, a, asb);
    bed_rümpfe_entfernen(b, asb->anweisungen);

    bed_module_zurücksetzen(b, module, auftrag->behalten);
    SPF_modul_t* ober = NULL;
    if (geber->typgeber != NULL && bed_hat_übergebene_typen(asb->anweisungen))
    {
        BED_auftrag_t darüber = { .geber = geber->typgeber, .argumente = geber->typgeber_argumente,
            .anweisungen = asb->anweisungen, .tiefe = geber->geber_tiefe, .behalten = auftrag->behalten };
        ober = bed_geber_bauen(b, &darüber, module);
        if (ober == NULL)
        {
            return NULL;
        }
    }
    bed_geber_stapel_setzen(b, geber, module);

    SEM_zone_t* global = spf_sem_zone(sp, geber->asb->dateiname, geber->system);
    global->modulkennung = spf_sem_zone_modulkennung(geber->global);
    SEM_t* sem = sem_neu(sp, asb, geber->system, global);
    *erg = sem;
    sem->ist_modul = true;
    sem->ist_teilprogramm = true;
    sem->bedingt_tiefe = geber->bedingt_tiefe + 1;
    sem->geber_tiefe = auftrag->tiefe + 1;
    sem->urbild = geber->urbild;
    if (ober != NULL)
    {
        sem->typgeber = ober->semantik;
        sem->typgeber_argumente = geber->typgeber_argumente;
        sem->monomorph_typen_cache = ober->semantik->monomorph_typen_cache;
        sem->umgebung_plan = ober->semantik->umgebung_plan;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&geber->späte_importe); ++i)
    {
        SEM_später_import_t import = bis_sf_wert(&geber->späte_importe, i);
        if (import.läuft || import.gesperrt)
        {
            import.läuft = false;
            import.fertig = true;
            import.gesperrt = true;
            bis_sf_hinzufügen(sp, &sem->späte_importe, import);
        }
    }

    bed_vorrat_einsetzen(b, module, sem);
    SPF_modul_t* modul = bis_sf_anfügen(sp, &module->module);
    *modul = (SPF_modul_t){
        .schlüssel = sem_texte_verbinden(sp, bis_text(auftrag->behalten > 0 ? "<aufrufer>" : "<importeur>"), geber->asb->dateiname),
        .angaben = bis_text(""),
        .pfad = geber->modul != NULL ? geber->modul->pfad : geber->asb->dateiname,
        .dateiname = geber->asb->dateiname,
        .typargumente = bis_text(""),
        .parameterwerte = bis_text(""),
        .status = SPF_MODUL_STATUS_WIRD_GELADEN,
    };
    sem_starten(b->schöpfer, sem, false);
    sem->zone = sem->global;
    if (auftrag->argumente != NULL)
    {
        bed_geber_typen_einsetzen(b, sem, auftrag->argumente, auftrag->anweisungen);
    }
    if (auftrag->bindungen != NULL)
    {
        bed_geber_bindungen_einsetzen(b, sem, auftrag, module);
    }
    if (ober != NULL)
    {
        sem_import_impls_übernehmen(sp, sem, ober);
    }
    modul->asb = asb;
    modul->zone = global;
    modul->semantik = sem;
    if (spf_diagnostik_hat_fehler(*sem->diagnostik))
    {
        modul->status = SPF_MODUL_STATUS_FEHLER;
        return NULL;
    }
    modul->status = SPF_MODUL_STATUS_GELADEN;
    modul->rang = module->geladen_anzahl++;
    sem->rümpfe_geprüft = true;
    return modul;
}

// Baut den Importeur oder Aufrufer in `module` auf und setzt seine Typen ein. NULL: es geht nicht
static SPF_modul_t*
bed_geber_bauen(BED_t* b, BED_auftrag_t* auftrag, SPF_modul_speicher_t* module)
{
    BIS_speicher_t* sp = b->speicher;
    SEM_t* geber = auftrag->geber;
    SYN_knoten_t* argumente = auftrag->argumente;
    if (geber == NULL || (argumente == NULL && auftrag->bindungen == NULL)
        || (argumente != NULL && argumente->herkunft == NULL) || auftrag->tiefe >= 8)
    {
        return NULL;
    }

    // Ein Teilprogramm und ein Aufbau enthalten nur, was sie selbst brauchen: gelesen wird aus dem vollständigen
    // Importeur, dessen Bedingungen und Konstanten feststehen. Welche Importe gerade laufen, weiß nur `geber`
    SEM_t* quelle = geber->urbild != NULL ? geber->urbild : geber;
    SPF_auflösung_t* auflösung = quelle->asb->auflösung != NULL ? quelle->asb->auflösung
        : argumente != NULL ? argumente->herkunft->auflösung : NULL;
    SEM_t sicht = *quelle;
    sicht.diagnostik = spf_diagnostik(sp);
    sicht.urbild = quelle;
    sicht.späte_importe = geber->späte_importe;
    sicht.bedingt_tiefe = geber->bedingt_tiefe;
    sicht.geber_tiefe = geber->geber_tiefe;
    if (geber->typgeber != NULL)
    {
        sicht.typgeber = geber->typgeber;
        sicht.typgeber_argumente = geber->typgeber_argumente;
    }
    BED_rümpfe_t rümpfe = { .geber = &sicht };
    bis_sf_init(&rümpfe.liste);
    BED_t g = { .schöpfer = b->schöpfer, .speicher = sp, .semantik = &sicht,
        .auflösung = auflösung != NULL ? auflösung : spf_auflösung(sp), .rümpfe = &rümpfe, .stapel = b->stapel, .ruf = b->ruf };
    bis_sf_init(&g.benutzt);

    // Jeder Versuch nimmt mindestens einem Rumpf den Platz
    for (;;)
    {
        BED_abschluss_t a = {0};
        if (!bed_geber_abschluss(&g, &a, auftrag))
        {
            return NULL;
        }
        SEM_t* sem = NULL;
        SPF_modul_t* erg = bed_geber_versuchen(&g, &a, auftrag, module, &sem);
        if (erg != NULL || sem == NULL || !bed_fehlerhafte_rümpfe_merken(&g, &a, sem->diagnostik))
        {
            for (n64 i = 0; i < bis_sf_anzahl(&rümpfe.liste); ++i)
            {
                BIS_text_t grund = bis_sf_element(&rümpfe.liste, i)->grund;
                if (grund.größe > 0)
                {
                    bis_sf_hinzufügen(sp, &b->ruf->gründe, grund);
                }
            }
            return erg;
        }
    }
}

// --- Gemerkte Werte -----------------------------------------------------------------------------

typedef struct BED_geber_wert_t
{
    void* wert;
    SEM_datentyp_t* datentyp;
    BIS_Feld(SPF_meldung_t*) meldungen; // nur bei einem Fehlschlag
} BED_geber_wert_t;

// Der Schlüssel für den Wert von `ziel` in dieser Ausprägung, über alle Teilprogramme hinweg derselbe. Leer: nicht merken
static BIS_text_t
bed_geber_schlüssel(BED_t* b, const SYN_knoten_t* ziel, const SEM_zone_t* bindungen)
{
    BIS_speicher_t* sp = b->speicher;
    const SEM_t* sem = b->semantik;
    if (sem->typgeber_argumente == NULL && bindungen == NULL)
    {
        return bis_text("");
    }
    const SEM_t* wurzel = b->aufrufer != NULL ? b->aufrufer : sem;
    while (wurzel->typgeber != NULL)
    {
        wurzel = wurzel->typgeber;
    }
    wurzel = wurzel->urbild != NULL ? wurzel->urbild : wurzel;

    SPF_spanne_t spanne = b->anpassung != NULL ? b->anpassung->block->spanne : ziel->spanne;
    char puffer[96];
    int n = snprintf(puffer, sizeof(puffer), "|%d-%d|%p|",
        (int)spanne.von.versatz, (int)spanne.bis.versatz, (const void*)wurzel);
    BIS_text_t erg = sem_texte_verbinden(sp, spf_stelle_datei(&spanne.von), sem_text_kopieren(sp, puffer, (g64)n));
    erg = sem_texte_verbinden(sp, erg, spf_sem_zone_modulkennung(sem->global));
    erg = sem_texte_verbinden(sp, erg, sem->modul != NULL ? sem->modul->schlüssel : bis_text(""));
    for (g32 i = 0; sem->typgeber_argumente != NULL
            && i < bis_feld_anzahl(sem->typgeber_argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        const SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(sem->typgeber_argumente->ausdruck->kompositum.eigenschaften, i);
        if (e->ist_typ)
        {
            if (e->typ == NULL)
            {
                return bis_text("");
            }
            erg = sem_texte_verbinden(sp, erg, bis_text("|"));
            erg = sem_texte_verbinden(sp, erg, sem_typ_text(sp, e->typ, true, 0)); // mit dem Ort der Deklaration
        }
    }
    for (g32 i = 0; bindungen != NULL && i < bis_feld_anzahl(bindungen->symbole); ++i)
    {
        const SEM_symbol_t* symbol = bis_feld_zgr_element(bindungen->symbole, i);
        w32 ist_wert = symbol->art != SYM_DATENTYP && anpassen_ist_parameter(symbol) && !symbol->ist_platzhalter;
        BIS_text_t typ = symbol->art == SYM_DATENTYP || ist_wert ? sem_typ_text(sp, symbol->datentyp, true, 0) : bis_text("");
        if (ist_wert)
        {
            n = snprintf(puffer, sizeof(puffer), ":%lld", (long long)symbol->konst_ganz_wert);
            typ = sem_texte_verbinden(sp, typ, sem_text_kopieren(sp, puffer, (g64)n));
        }
        if (typ.größe == 0 || strstr(typ.daten, "Platzhalter:") != NULL) // Texte und offene Typen
        {
            return bis_text("");
        }
        erg = sem_texte_verbinden(sp, erg, bis_text("|"));
        erg = sem_texte_verbinden(sp, erg, symbol->name);
        erg = sem_texte_verbinden(sp, erg, bis_text("="));
        erg = sem_texte_verbinden(sp, erg, typ);
    }
    return erg;
}

// Ein Fehlschlag gilt nur, solange dieselben Importe laufen: ein Kreis ist einer nur von innen
static BIS_text_t
bed_geber_fehlschlüssel(BED_t* b, BIS_text_t schlüssel)
{
    if (schlüssel.größe == 0)
    {
        return schlüssel;
    }
    BIS_text_t erg = sem_texte_verbinden(b->speicher, schlüssel, bis_text("|läuft"));
    const SEM_t* erster = b->semantik->typgeber != NULL ? b->semantik->typgeber : b->aufrufer;
    for (const SEM_t* s = erster; s != NULL; s = s->typgeber)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&s->späte_importe); ++i)
        {
            const SEM_später_import_t* import = bis_sf_element(&s->späte_importe, i);
            if (import->läuft || import->gesperrt)
            {
                char puffer[32];
                int n = snprintf(puffer, sizeof(puffer), ":%d", (int)import->anweisung->spanne.von.versatz);
                erg = sem_texte_verbinden(b->speicher, erg, sem_text_kopieren(b->speicher, puffer, (g64)n));
            }
        }
        erg = sem_texte_verbinden(b->speicher, erg, bis_text("|"));
    }
    return erg;
}

// Mit den Meldungen ab `ab`, falls es ein Fehlschlag war
static void
bed_geber_wert_merken(BED_t* b, BIS_text_t schlüssel, const SYN_knoten_t* ziel, g32 ab)
{
    BIS_tabelle_t* werte = b->schöpfer->module->geber_werte;
    if (schlüssel.größe == 0 || werte == NULL)
    {
        return;
    }
    BED_geber_wert_t* merken = b->speicher->Anfordern(b->speicher, sizeof(BED_geber_wert_t));
    *merken = (BED_geber_wert_t){ .wert = ziel->wert, .datentyp = ziel->datentyp,
        .meldungen = bis_feld_zgr(b->speicher, sizeof(SPF_meldung_t)) };
    BIS_feld_t alle = b->semantik->diagnostik->meldungen;
    for (g32 i = ab; i < bis_feld_anzahl(alle); ++i)
    {
        bis_feld_zgr_hinzufügen(b->speicher, &merken->meldungen, bis_feld_zgr_element(alle, i));
    }
    bis_tabelle_setzen(b->speicher, werte, schlüssel, merken);
}

// Solange der zweite Lauf einer Bedingung nicht fertig ist, darf ihn nichts darin noch einmal beginnen. Was darum
// scheitert, gehört zu demselben Kreis und scheitert auch sonst: auch das darf gemerkt werden
static void
bed_geber_lauf_merken(BED_t* b, BIS_text_t schlüssel, w32 läuft)
{
    static g32 zeichen;
    BIS_tabelle_t* werte = b->schöpfer->module->geber_werte;
    if (schlüssel.größe > 0 && werte != NULL)
    {
        bis_tabelle_setzen(b->speicher, werte,
            sem_texte_verbinden(b->speicher, schlüssel, bis_text("|jetzt")), läuft ? (void*)&zeichen : NULL);
    }
}

static w32
bed_geber_läuft(BED_t* b, BIS_text_t schlüssel)
{
    BIS_tabelle_t* werte = b->schöpfer->module->geber_werte;
    return schlüssel.größe > 0 && werte != NULL
        && bis_tabelle_suchen(werte, sem_texte_verbinden(b->speicher, schlüssel, bis_text("|jetzt"))) != NULL;
}

static SEM_zone_t*
bed_bindungen_kopieren(BED_t* b, const SEM_zone_t* bindungen)
{
    SEM_zone_t* erg = spf_sem_zone(b->speicher, bindungen->name, NULL);
    for (g32 i = 0; i < bis_feld_anzahl(bindungen->symbole); ++i)
    {
        SEM_symbol_t kopie = *spf_sem_zone_symbol((SEM_zone_t*)bindungen, i);
        spf_sem_zone_symbol_registrieren(b->speicher, erg, kopie.name, &kopie);
    }
    return erg;
}

// Steht in den Meldungen ab `ab`, warum es den Rumpf einer gerufenen Methode nicht gibt?
static w32
bed_nennt_grund(BED_ruf_t* ruf, const BIS_feld_t* meldungen, g32 ab)
{
    for (g32 i = ab; i < bis_feld_anzahl(*meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(*meldungen, i);
        for (n64 k = 0; m->fehler != NULL && k < bis_sf_anzahl(&ruf->gründe); ++k)
        {
            if (strstr(m->fehler->text.daten, bis_sf_wert(&ruf->gründe, k).daten) != NULL)
            {
                return true;
            }
        }
    }
    return false;
}

// Die Kennung hinter `SENKER_MELDUNG_OHNE_RUMPF` in den Meldungen ab `ab`, sonst leer
static BIS_text_t
bed_verlangter_rumpf(BED_t* b, const BIS_feld_t* meldungen, g32 ab)
{
    static const char meldung[] = SENKER_MELDUNG_OHNE_RUMPF;
    g64 länge = (g64)sizeof(meldung) - 1;
    for (g32 i = ab; i < bis_feld_anzahl(*meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(*meldungen, i);
        for (g64 k = 0; m->fehler != NULL && k + länge < (g64)m->fehler->text.größe; ++k)
        {
            if (memcmp(m->fehler->text.daten + k, meldung, (size_t)länge) == 0)
            {
                return sem_text_kopieren(
                    b->speicher, m->fehler->text.daten + k + länge, (g64)m->fehler->text.größe - k - länge);
            }
        }
    }
    return bis_text("");
}
