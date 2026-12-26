// Generische Routinen als Überladungen (sss-z6f, k/overloading.md 2.5)
//
// Eine Vorlage hat keine Signatur. Ob sie zu einem Aufruf passt, zeigt eine Probe: Die Argumente an den `?`-Stellen
// binden die Parameter, die Schranken müssen gelten, und mit den gebundenen Typen steht fest, was jeder Parameter
// annimmt. Ausgeprägt wird erst die gewählte. Passen mehrere gleich gut, gewinnt die speziellere: `G32` vor `[]?T`
// vor `?T | Vertrag` vor `?T`.
//
// Wird von `semantik_überladung.c` eingebunden.

typedef struct
{
    SEM_symbol_t* symbol;
    SEM_impl_methode_t* methode; // NULL: eine freie Routine
    SYN_knoten_t** stellen;      // je Argument die Typangabe seines Parameters; NULL bei `?T | typ` und `?n | G32`
    w32 passt;
    g32 ungültig;   // Argumente, die hier ein Wert sein müssten und sich nicht auswerten ließen
    g32 ungenau;    // Argumente, die nur durch Anpassung (Literal, Einbettung, `*dyn`) passen
    g32 aufgefüllt; // Standardwerte und variadische Reste
    BIS_text_t abgelehnt; // die Meldung, mit der `#anpassen` abgelehnt hat; sonst leer
} SEM_überladung_kandidat_t;

static BIS_feld_t
sem_überladung_generik_parameter(const SEM_symbol_t* symbol)
{
    return symbol->knoten->deklaration->generik_parameter;
}

// Die Namen, die Signatur und Rumpf der Vorlage sehen
static SEM_zone_t*
sem_überladung_heimat(SEM_t* semantik, const SEM_symbol_t* vorlage)
{
    return vorlage->zone != NULL && vorlage->zone->über != NULL ? vorlage->zone->über : semantik->global;
}

static SEM_zone_t*
sem_überladung_zone(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_symbol_t* vorlage, SEM_datentyp_t** typen, g64* konst,
    w32* ist_konst)
{
    BIS_feld_t gparams = sem_überladung_generik_parameter(vorlage);
    SEM_zone_t* vorher_global = semantik->global;
    semantik->global = sem_überladung_heimat(semantik, vorlage);
    SEM_zone_t* erg = sem_generik_bindungs_zone_erstellen(
        speicher, semantik, gparams, typen, konst, ist_konst, bis_feld_anzahl(gparams));
    semantik->global = vorher_global;
    return erg;
}

// Der Typ, den die Angabe `spez` der Vorlage in `zone` meint. Die Angabe selbst bleibt unberührt
static SEM_datentyp_t*
sem_überladung_typ_in_zone(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_symbol_t* vorlage, SYN_knoten_t* spez, SEM_zone_t* zone)
{
    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_datentyp_t* vorher_ego = semantik->aktuelles_ego_typ;
    SEM_impl_eintrag_t* vorher_impl = semantik->aktuelles_impl;
    if (vorlage->methoden_impl != NULL)
    {
        semantik->aktuelles_ego_typ = vorlage->methoden_impl->ziel_typ;
        semantik->aktuelles_impl = vorlage->methoden_impl;
    }
    semantik->zone = zone;
    SEM_datentyp_t* erg = sem_spezifizierung_analysieren(speicher, semantik, syn_knoten_klonen(speicher, spez));
    if (Datentyp_Gültig(erg) && Symbol_Gültig(erg->symbol))
    {
        sem_datentyp_abschließen(speicher, semantik, erg->symbol, erg, false);
    }
    semantik->zone = vorher_zone;
    semantik->aktuelles_ego_typ = vorher_ego;
    semantik->aktuelles_impl = vorher_impl;
    return erg;
}

// --- Welche Überladung ist spezieller? ----------------------------------------------------------

#define SEM_UNVERGLEICHBAR 2

// Zwei Teilvergleiche zu einem: -1 (links spezieller), 0 (gleich), 1 oder unvergleichbar
static g32
sem_überladung_vergleiche_verbinden(g32 a, g32 b)
{
    if (a == 0 || a == b)
    {
        return b;
    }
    return b == 0 ? a : SEM_UNVERGLEICHBAR;
}

// 0: fester Typ, 1: ein Typ mit offenen Teilen (`[]?T`), 2: `T`, das ein anderer Parameter bestimmt,
// 3: `?T` mit Schranke, 4: `?T`
static g32
sem_überladung_offenheit(BIS_speicher_t* speicher, SYN_knoten_t* spez, BIS_feld_t gparams)
{
    g32 anzahl = bis_feld_anzahl(gparams);
    if (anzahl == 0 || !Spezifizierung_Gültig(spez))
    {
        return 0;
    }
    if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        g32 i = sem_generik_index(gparams, spez->spezifizierung->bezeichner.name);
        if (i >= 0)
        {
            const SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
            return !spez->spezifizierung->ist_bestimmend ? 2 : bis_feld_anzahl(gp->schranken) > 0 ? 3 : 4;
        }
    }
    w32* ungebunden = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(w32));
    memset(ungebunden, 0, (size_t)anzahl * sizeof(w32));
    return sem_generik_hat_markierung(spez) || sem_closure_schranke_offen(spez, gparams, ungebunden) ? 1 : 0;
}

static g32
sem_überladung_angaben_vergleichen(
    BIS_speicher_t* speicher, SYN_knoten_t* a, BIS_feld_t gparams_a, SYN_knoten_t* b, BIS_feld_t gparams_b)
{
    // Ein Wert, der beim Erstellen feststeht, ist spezieller als jeder andere
    if (a == NULL || b == NULL)
    {
        return a == b ? 0 : a == NULL ? -1 : 1;
    }
    g32 offen_a = sem_überladung_offenheit(speicher, a, gparams_a);
    g32 offen_b = sem_überladung_offenheit(speicher, b, gparams_b);
    if (offen_a != offen_b)
    {
        if (offen_a + offen_b == 5 && offen_a >= 2 && offen_b >= 2)
        {
            return SEM_UNVERGLEICHBAR; // `T` und `?U | Vertrag` schränken Verschiedenes ein
        }
        return offen_a < offen_b ? -1 : 1;
    }
    if (offen_a != 1 || a->art != b->art)
    {
        return 0;
    }
    if (a->art == AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER)
    {
        return sem_überladung_angaben_vergleichen(
            speicher, a->spezifizierung->zeiger.basis, gparams_a, b->spezifizierung->zeiger.basis, gparams_b);
    }
    if (a->art == AST_KNOTEN_SPEZIFIZIERUNG_FELD)
    {
        g32 erg = sem_überladung_angaben_vergleichen(
            speicher, a->spezifizierung->feld.basis, gparams_a, b->spezifizierung->feld.basis, gparams_b);
        return sem_überladung_vergleiche_verbinden(
            erg, (g32)a->spezifizierung->index_bestimmend - (g32)b->spezifizierung->index_bestimmend);
    }
    BIS_feld_t targs_a;
    BIS_feld_t targs_b;
    if (a->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        targs_a = a->spezifizierung->bezeichner.typ_argumente;
        targs_b = b->spezifizierung->bezeichner.typ_argumente;
    }
    else if (a->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
    {
        targs_a = a->spezifizierung->assoziiert.typ_argumente;
        targs_b = b->spezifizierung->assoziiert.typ_argumente;
    }
    else
    {
        return 0;
    }
    g32 erg = 0;
    for (g32 i = 0; i < bis_feld_anzahl(targs_a) && i < bis_feld_anzahl(targs_b); ++i)
    {
        SYN_knoten_t* ta = bis_feld_zgr_element(targs_a, i);
        SYN_knoten_t* tb = bis_feld_zgr_element(targs_b, i);
        if (ta->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG && tb->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
        {
            erg = sem_überladung_vergleiche_verbinden(
                erg, sem_überladung_angaben_vergleichen(speicher, ta, gparams_a, tb, gparams_b));
        }
    }
    return erg;
}

// Ist `a` an keiner Stelle allgemeiner als `b` und an mindestens einer spezieller?
static w32
sem_überladung_ist_spezieller(
    BIS_speicher_t* speicher, const SEM_überladung_kandidat_t* a, const SEM_überladung_kandidat_t* b, g32 stellen)
{
    g32 erg = 0;
    for (g32 i = 0; i < stellen; ++i)
    {
        erg = sem_überladung_vergleiche_verbinden(erg, sem_überladung_angaben_vergleichen(speicher,
            a->stellen[i], sem_überladung_generik_parameter(a->symbol),
            b->stellen[i], sem_überladung_generik_parameter(b->symbol)));
    }
    return erg == -1;
}

// --- Passt eine Vorlage zu den Argumenten? ------------------------------------------------------

typedef struct
{
    SEM_symbol_t* vorlage;
    BIS_feld_t gparams;
    g32 anzahl;
    SEM_datentyp_t** typen;
    g64* konst;
    w32* gebunden;
    w32* ist_konst;
} SEM_überladung_probe_t;

static SEM_überladung_probe_t
sem_überladung_probe(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* vorlage)
{
    SEM_überladung_probe_t p = { .vorlage = vorlage, .gparams = sem_überladung_generik_parameter(vorlage) };
    p.anzahl = bis_feld_anzahl(p.gparams);
    p.typen = speicher->Anfordern(speicher, (g64)p.anzahl * (g64)sizeof(SEM_datentyp_t*));
    p.konst = speicher->Anfordern(speicher, (g64)p.anzahl * (g64)sizeof(g64));
    p.gebunden = speicher->Anfordern(speicher, (g64)p.anzahl * (g64)sizeof(w32));
    p.ist_konst = speicher->Anfordern(speicher, (g64)p.anzahl * (g64)sizeof(w32));
    memset(p.typen, 0, (size_t)p.anzahl * sizeof(SEM_datentyp_t*));
    memset(p.konst, 0, (size_t)p.anzahl * sizeof(g64));
    memset(p.gebunden, 0, (size_t)p.anzahl * sizeof(w32));
    sem_generik_arten_klären(semantik, vorlage, p.gparams);
    for (g32 i = 0; i < p.anzahl; ++i)
    {
        p.ist_konst[i] = ((SYN_generik_param_t*)bis_feld_zgr_element(p.gparams, i))->ist_konst;
    }
    return p;
}

// Sind alle Parameter gebunden und ihre Schranken erfüllt? Liefert dann die Zone mit ihren Namen, sonst NULL
static SEM_zone_t*
sem_überladung_probe_abschließen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_überladung_kandidat_t* kd, SEM_überladung_probe_t* p)
{
    for (g32 i = 0; i < p->anzahl; ++i)
    {
        if (!p->gebunden[i])
        {
            return NULL;
        }
        if (p->ist_konst[i])
        {
            p->typen[i] = semantik->typen.n64;
        }
    }
    // Ein Fehler im Block verfällt hier; er wird gemeldet, wenn die Vorlage gewählt ist
    if (sem_anpassen(semantik, p->vorlage, p->typen, p->konst, p->ist_konst, p->anzahl) == SEM_ANPASSUNG_ABGELEHNT)
    {
        kd->abgelehnt = semantik->anpassung_grund;
        return NULL;
    }
    SEM_zone_t* zone = sem_überladung_zone(speicher, semantik, p->vorlage, p->typen, p->konst, p->ist_konst);
    return sem_generik_schranken_prüfen(speicher, semantik, p->gparams,
        p->vorlage->knoten->deklaration->wobei_schranken, p->typen, p->ist_konst, p->anzahl, zone,
        p->vorlage->knoten->spanne, true) ? zone : NULL;
}

// Eine Closure an der Stelle `?F | Vertrag`: Gebaut wird sie erst für die gewählte Überladung. Hier zählt, ob der
// Vertrag feststeht und zu ihr passt; bis dahin steht ein offener Typ für sie, der ihn erfüllt
static w32
sem_überladung_closure_binden(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_überladung_probe_t* p, const SYN_knoten_t* arg, g32 stelle)
{
    const char* grund = NULL;
    SEM_datentyp_t* vertrag = sem_closure_schranke_vertrag(
        speicher, semantik, p->vorlage, stelle, p->typen, p->konst, p->gebunden, p->ist_konst, &grund);
    if (vertrag == NULL || !sem_closure_passt_zu_vertrag(speicher, semantik, arg, vertrag))
    {
        return false;
    }
    const SYN_generik_param_t* gp = bis_feld_zgr_element(p->gparams, stelle);
    SEM_datentyp_t* offen = sem_datentyp_generik_param(speicher, gp->name, stelle);
    bis_feld_zgr_hinzufügen(speicher, &offen->generik_param.schranken, &vertrag);
    p->typen[stelle] = offen;
    p->gebunden[stelle] = true;
    return true;
}

// Bindet die Vorlage von `kd` an die Argumente. `argumente` sind alle des Aufrufs, `werte` nur die, denen ein
// Parameter entspricht; `erster` ist der Parameter des ersten davon, ab `fest` ist er variadisch. Setzt in
// `ist_closure`, was hier schon geprüft ist. Liefert die Zone mit den gebundenen Namen, NULL: sie passt nicht
static SEM_zone_t*
sem_überladung_vorlage_binden(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_überladung_kandidat_t* kd, BIS_feld_t argumente,
    SYN_knoten_t** werte, g32 anzahl, BIS_feld_t parameter, g32 erster, g32 fest, g32 davor, w32* ist_closure)
{
    SEM_überladung_probe_t p = sem_überladung_probe(speicher, semantik, kd->symbol);
    for (g32 i = 0; i < p.anzahl; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(p.gparams, i);
        if (gp->argument_position < 0)
        {
            continue;
        }
        SYN_knoten_t* arg = bis_feld_zgr_element(argumente, gp->argument_position + davor);
        if (gp->ist_konst)
        {
            p.gebunden[i] = sem_generik_wert_argument(speicher, semantik, gp, arg, &p.konst[i]);
        }
        else
        {
            p.typen[i] = sem_generik_typ_argument(speicher, semantik, arg);
            p.gebunden[i] = Datentyp_Gültig(p.typen[i]);
        }
        if (!p.gebunden[i])
        {
            return NULL;
        }
    }

    for (g32 a = 0; a < anzahl; ++a)
    {
        SYN_knoten_t* arg = werte[a];
        SYN_knoten_t* param = bis_feld_zgr_element(parameter, erster + (a < fest ? a : fest));
        SYN_knoten_t* spez = param->deklaration->spezifizierung;
        if (!sem_generik_hat_markierung(spez))
        {
            continue;
        }
        w32 als_zeiger = false;
        if (a < fest && sem_closure_schranken_stelle(arg, spez, p.gparams, &als_zeiger) >= 0)
        {
            ist_closure[a] = true;
            continue;
        }
        if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH)
        {
            arg = bis_feld_zgr_element(arg->ausdruck->variadisch.elemente, 0); // `..folge` hat den Typ des Parameters
        }
        else if (a >= fest)
        {
            spez = spez->spezifizierung->feld.basis;
        }
        if (arg != NULL && !sem_überladung_ist_kontextabhängig(arg) && !sem_überladung_ist_typ(arg) &&
            arg->symbol != semantik->typen.symbol_nichts && Datentyp_Gültig(arg->datentyp))
        {
            sem_generik_unifizieren(spez, sem_typ_konkretisieren(semantik, arg->datentyp),
                p.gparams, p.typen, p.konst, p.gebunden);
        }
    }
    // Der Vertrag einer Closure kann an den Typen der übrigen Argumente hängen
    w32 mit_closure = false;
    for (g32 a = 0; a < anzahl; ++a)
    {
        w32 als_zeiger = false;
        if (ist_closure[a])
        {
            SYN_knoten_t* param = bis_feld_zgr_element(parameter, erster + a);
            g32 stelle = sem_closure_schranken_stelle(
                werte[a], param->deklaration->spezifizierung, p.gparams, &als_zeiger);
            if (!sem_überladung_closure_binden(speicher, semantik, &p, werte[a], stelle))
            {
                return NULL;
            }
            mit_closure = true;
        }
    }
    semantik->in_definitionsprüfung += mit_closure ? 1 : 0; // Ausprägungen mit dem offenen Typ sind vorläufig
    SEM_zone_t* erg = sem_überladung_probe_abschließen(speicher, semantik, kd, &p);
    semantik->in_definitionsprüfung -= mit_closure ? 1 : 0;
    return erg;
}

// Passt eine generische Überladung zum erwarteten Routinentyp? (`f | (G32) -> G32 = Name`)
static w32
sem_überladung_vorlage_als_wert(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_überladung_kandidat_t* kd, const SEM_datentyp_t* erwartet)
{
    SEM_überladung_probe_t p = sem_überladung_probe(speicher, semantik, kd->symbol);
    BIS_feld_t parameter;
    g32 anzahl = bis_feld_anzahl(erwartet->routine.parameter);
    if (sem_routine_syntax_parameter(kd->symbol->knoten, &parameter) == NULL || bis_feld_anzahl(parameter) != anzahl)
    {
        return false;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* param = bis_feld_zgr_element(parameter, i);
        kd->stellen[i] = param->deklaration->spezifizierung;
        sem_generik_unifizieren(kd->stellen[i], *(SEM_datentyp_t**)bis_feld_zgr_element(erwartet->routine.parameter, i),
            p.gparams, p.typen, p.konst, p.gebunden);
    }
    for (g32 i = 0; i < p.anzahl; ++i)
    {
        if (((SYN_generik_param_t*)bis_feld_zgr_element(p.gparams, i))->argument_position >= 0)
        {
            return false; // Typen und Werte zur Erstellungszeit nennt ein Routinentyp nicht
        }
    }
    SEM_zone_t* zone = sem_überladung_probe_abschließen(speicher, semantik, kd, &p);
    for (g32 i = 0; zone != NULL && i < anzahl; ++i)
    {
        SEM_datentyp_t* typ = sem_überladung_typ_in_zone(speicher, semantik, kd->symbol, kd->stellen[i], zone);
        if (!Datentyp_Gültig(typ) || !bis_text_ist_gleich(sem_überladung_typ_schlüssel(speicher, typ),
                sem_überladung_typ_schlüssel(speicher,
                    *(SEM_datentyp_t**)bis_feld_zgr_element(erwartet->routine.parameter, i))))
        {
            return false;
        }
    }
    return zone != NULL;
}

// --- Sind zwei Vorlagen dieselbe Überladung? ----------------------------------------------------

// Die Verträge und Vorlagen, die der Parameter `gp` verlangt
static BIS_Feld(SEM_datentyp_t*)
sem_überladung_schranken(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_symbol_t* vorlage, const SYN_generik_param_t* gp,
    SEM_zone_t* zone)
{
    BIS_Feld(SEM_datentyp_t*) erg = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    for (g32 i = 0; i < bis_feld_anzahl(gp->schranken); ++i)
    {
        SYN_knoten_t* spez = bis_feld_zgr_element(gp->schranken, i);
        SEM_zone_t* vorher = semantik->zone;
        semantik->zone = zone;
        SEM_datentyp_t* dt = sem_generik_schranke_vorlage(semantik, spez);
        semantik->zone = vorher;
        if (dt == NULL)
        {
            dt = sem_überladung_typ_in_zone(speicher, semantik, vorlage, spez, zone);
        }
        bis_feld_zgr_hinzufügen(speicher, &erg, &dt);
    }
    return erg;
}

static w32
sem_überladung_schranken_gleich(BIS_Feld(SEM_datentyp_t*) a, BIS_Feld(SEM_datentyp_t*) b)
{
    w32 gleich = bis_feld_anzahl(a) == bis_feld_anzahl(b);
    for (g32 i = 0; i < bis_feld_anzahl(a) && gleich; ++i)
    {
        gleich = false;
        for (g32 k = 0; k < bis_feld_anzahl(b) && !gleich; ++k)
        {
            gleich = *(SEM_datentyp_t**)bis_feld_zgr_element(a, i) == *(SEM_datentyp_t**)bis_feld_zgr_element(b, k);
        }
    }
    return gleich;
}

// Nehmen beide Vorlagen dieselben Argumente? Die Namen der Parameter zählen nicht, ihre Schranken schon: `?T | V` und
// `?T` stehen nebeneinander. `wobei` gilt immer als Unterschied, dann entscheidet der Aufruf
static w32
sem_überladung_vorlagen_gleich(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* a, SEM_symbol_t* b)
{
    BIS_feld_t gparams_a = sem_überladung_generik_parameter(a);
    BIS_feld_t gparams_b = sem_überladung_generik_parameter(b);
    BIS_feld_t params_a;
    BIS_feld_t params_b;
    g32 anzahl = bis_feld_anzahl(gparams_a);
    if (anzahl != bis_feld_anzahl(gparams_b) ||
        bis_feld_anzahl(a->knoten->deklaration->wobei_schranken) > 0 ||
        bis_feld_anzahl(b->knoten->deklaration->wobei_schranken) > 0 ||
        sem_routine_syntax_parameter(a->knoten, &params_a) == NULL ||
        sem_routine_syntax_parameter(b->knoten, &params_b) == NULL ||
        bis_feld_anzahl(params_a) != bis_feld_anzahl(params_b))
    {
        return false;
    }
    SEM_überladung_probe_t p = sem_überladung_probe(speicher, semantik, a);
    sem_generik_arten_klären(semantik, b, gparams_b);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_generik_param_t* ga = bis_feld_zgr_element(gparams_a, i);
        SYN_generik_param_t* gb = bis_feld_zgr_element(gparams_b, i);
        if (ga->ist_konst != gb->ist_konst || ga->argument_position != gb->argument_position)
        {
            return false;
        }
        p.konst[i] = i + 1; // verschieden, damit `[N]T` und `[M]T` sich unterscheiden
        p.typen[i] = semantik->typen.n64;
        if (!ga->ist_konst)
        {
            p.typen[i] = sem_datentyp_generik_param(speicher, ga->name, i);
            p.typen[i]->generik_param.identität = sem_generik_param_identität(speicher, semantik, ga);
        }
    }

    // Beide Signaturen mit denselben offenen Typen lesen, wie bei einer Definitionsprüfung
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    w32 vorher_unentschieden = semantik->unentschieden;
    semantik->in_definitionsprüfung += 1;
    SEM_zone_t* zone_a = sem_überladung_zone(speicher, semantik, a, p.typen, p.konst, p.ist_konst);
    SEM_zone_t* zone_b = sem_überladung_zone(speicher, semantik, b, p.typen, p.konst, p.ist_konst);
    w32 gleich = true;
    for (g32 i = 0; i < anzahl && gleich; ++i)
    {
        if (p.ist_konst[i])
        {
            continue;
        }
        BIS_Feld(SEM_datentyp_t*) sa = sem_überladung_schranken(
            speicher, semantik, a, bis_feld_zgr_element(gparams_a, i), zone_a);
        gleich = sem_überladung_schranken_gleich(sa, sem_überladung_schranken(
            speicher, semantik, b, bis_feld_zgr_element(gparams_b, i), zone_b));
        for (g32 s = 0; s < bis_feld_anzahl(sa); ++s)
        {
            SEM_datentyp_t* dt = *(SEM_datentyp_t**)bis_feld_zgr_element(sa, s);
            if (Datentyp_Gültig(dt) && dt->art == SPF_DATENTYP_ART_VERTRAG && !dt->ist_generisch_vorlage)
            {
                bis_feld_zgr_hinzufügen(speicher, &p.typen[i]->generik_param.schranken, &dt);
            }
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(params_a) && gleich; ++i)
    {
        SYN_knoten_t* pa = bis_feld_zgr_element(params_a, i);
        SYN_knoten_t* pb = bis_feld_zgr_element(params_b, i);
        SEM_datentyp_t* ta = sem_überladung_typ_in_zone(speicher, semantik, a, pa->deklaration->spezifizierung, zone_a);
        SEM_datentyp_t* tb = sem_überladung_typ_in_zone(speicher, semantik, b, pb->deklaration->spezifizierung, zone_b);
        gleich = Datentyp_Gültig(ta) && Datentyp_Gültig(tb) &&
            syn_parameter_ist_variadisch(pa) == syn_parameter_ist_variadisch(pb) &&
            (ta == tb || bis_text_ist_gleich(sem_überladung_typ_schlüssel(speicher, ta),
                                             sem_überladung_typ_schlüssel(speicher, tb)));
    }
    semantik->in_definitionsprüfung -= 1;
    semantik->unentschieden = vorher_unentschieden;
    bis_feld_kürzen(&semantik->diagnostik->meldungen, gemeldet);
    return gleich;
}

// --- Für Meldungen ------------------------------------------------------------------------------

// `(?T | Anzeige; []T)`: die Parameter einer Vorlage, wie sie dastehen
static BIS_text_t
sem_überladung_vorlage_text(BIS_speicher_t* speicher, const SEM_symbol_t* vorlage)
{
    BIS_feld_t gparams = sem_überladung_generik_parameter(vorlage);
    BIS_feld_t parameter;
    if (sem_routine_syntax_parameter(vorlage->knoten, &parameter) == NULL)
    {
        return bis_text("()");
    }
    const SYN_ausdruck_t* routine = vorlage->knoten->deklaration->routine.ausdruck->ausdruck;
    BIS_text_t text = bis_text("(");
    g32 nächster = 0;
    if (routine->routine.ist_methode)
    {
        text = sem_texte_verbinden(speicher, text, bis_text(routine->routine.ego_ist_zeiger ? "*ego" : "ego"));
        nächster = 1;
    }
    g32 stellen = bis_feld_anzahl(parameter) - nächster;
    for (g32 g = 0; g < bis_feld_anzahl(gparams); ++g)
    {
        stellen += ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, g))->argument_position >= 0 ? 1 : 0;
    }
    for (g32 stelle = 0; stelle < stellen; ++stelle)
    {
        SYN_generik_param_t* gp = NULL; // `?T | typ` oder `?n | G32` an dieser Stelle
        for (g32 g = 0; g < bis_feld_anzahl(gparams) && gp == NULL; ++g)
        {
            SYN_generik_param_t* kandidat = bis_feld_zgr_element(gparams, g);
            gp = kandidat->argument_position == stelle ? kandidat : NULL;
        }
        SYN_knoten_t* spez = NULL;
        if (stelle > 0 || routine->routine.ist_methode)
        {
            text = sem_texte_verbinden(speicher, text, bis_text(";"));
        }
        if (gp != NULL)
        {
            text = sem_texte_verbinden(speicher, sem_texte_verbinden(speicher, text, bis_text("?")), gp->name);
            text = sem_texte_verbinden(speicher, text, bis_text(" | "));
            spez = gp->ist_konst ? gp->konst_typ : NULL;
            if (spez == NULL)
            {
                text = sem_texte_verbinden(speicher, text, bis_text(SCHLÜSSELWORT_TYP));
            }
        }
        else if (nächster < bis_feld_anzahl(parameter))
        {
            SYN_knoten_t* param = bis_feld_zgr_element(parameter, nächster++);
            spez = param->deklaration->spezifizierung;
        }
        if (Spezifizierung_Gültig(spez))
        {
            if (gp == NULL && spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER && spez->spezifizierung->ist_bestimmend)
            {
                text = sem_texte_verbinden(speicher, text, bis_text("?")); // die Spanne beginnt beim Namen
            }
            text = sem_texte_verbinden(speicher, text, spf_spanne_text_kopieren(speicher, spez->spanne));
        }
        // Schranken stehen hinter der Angabe, die ihren Parameter bestimmt
        for (g32 g = 0; g < bis_feld_anzahl(gparams); ++g)
        {
            const SYN_generik_param_t* k = bis_feld_zgr_element(gparams, g);
            w32 hier = gp != NULL ? k == gp : spez != NULL && k->argument_position < 0 &&
                k->spanne.von.versatz >= spez->spanne.von.versatz && k->spanne.von.versatz < spez->spanne.bis.versatz;
            for (g32 s = 0; hier && s < bis_feld_anzahl(k->schranken); ++s)
            {
                SYN_knoten_t* schranke = bis_feld_zgr_element(k->schranken, s);
                text = sem_texte_verbinden(speicher, text, bis_text(s == 0 ? " | " : " ∧ "));
                text = sem_texte_verbinden(speicher, text, spf_spanne_text_kopieren(speicher, schranke->spanne));
            }
        }
    }
    return sem_texte_verbinden(speicher, text, bis_text(")"));
}
