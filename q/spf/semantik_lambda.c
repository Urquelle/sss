// Lambdas (sss-wkzi): Routinen als Ausdruck, `(x | G32) -> G32 { … }`.
//
// Jedes Lambda wird eine namenlose Routine. Sie steht wie die Ausprägung einer generischen Routine in
// `monomorph_routinen`; Import, Senker und Backends behandeln sie dadurch wie jede andere, und der
// Routinenwert bleibt ein Wort groß. Ihr Bereich liegt in dem der umgebenden Routine, damit dortige Typen,
// Konstanten und Typparameter gelten. Lokale Variablen von dort kann sie nicht einfangen; das können nur
// Closures (semantik_closure.c).

// `(x | G32) { … }` ohne `->`: der Rückgabetyp kommt vom erwarteten Routinentyp
static w32
sem_ist_lambda_ohne_rückgabe(const SYN_knoten_t* k)
{
    while (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_KLAMMER && k->ausdruck != NULL)
    {
        k = k->ausdruck->klammer.ausdruck;
    }
    return k != NULL && k->art == AST_KNOTEN_AUSDRUCK_ROUTINE && k->ausdruck != NULL &&
        k->ausdruck->routine.prägung_ziel == NULL && bis_feld_anzahl(k->ausdruck->routine.rückgaben) == 0 &&
        !Spezifizierung_Gültig(k->ausdruck->routine.rückgabe);
}

// Das Symbol der namenlosen Routine eines geprüften Lambdas (auch in Klammern), sonst NULL
SEM_symbol_t*
sem_lambda_symbol(const SYN_knoten_t* k)
{
    while (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_KLAMMER && k->ausdruck != NULL)
    {
        k = k->ausdruck->klammer.ausdruck;
    }
    return k != NULL && k->art == AST_KNOTEN_AUSDRUCK_ROUTINE && k->ausdruck != NULL &&
        k->ausdruck->routine.lambda != NULL ? k->ausdruck->routine.lambda->symbol : NULL;
}

// Meint `name` eine lokale Variable (oder einen Parameter) außerhalb des laufenden Lambdas?
static w32
sem_lambda_fängt_ein(SEM_t* semantik, BIS_text_t name)
{
    w32 außerhalb = false;
    for (SEM_zone_t* z = semantik->zone; z != NULL && z != semantik->global; z = z->über)
    {
        SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(z, name, false);
        if (symbol != NULL)
        {
            if (!außerhalb || symbol->ist_umgebung)
            {
                return false;
            }
            if (symbol->mit_basis != NULL)
            {
                // »mit«-Name: es zählt, woran er hängt (Modul und `umgebung` sind überall sichtbar)
                SYN_knoten_t* basis = symbol->mit_basis;
                while (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
                {
                    basis = basis->ausdruck->eigenschaft.basis;
                }
                return basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                    !bis_text_ist_gleich(basis->ausdruck->bezeichner.wert, name) &&
                    sem_lambda_fängt_ein(semantik, basis->ausdruck->bezeichner.wert);
            }
            return symbol->art == SYM_VARIABLE ||
                (symbol->art == SYM_KONSTANTE && !symbol->hat_konst_wert && symbol->konst_ausdruck == NULL &&
                 (symbol->knoten == NULL || symbol->knoten->art != AST_KNOTEN_DEKLARATION_KONSTANTE));
        }
        if (z->ist_lambda)
        {
            außerhalb = true;
        }
        else if (z->ist_routine)
        {
            return false; // darüber liegen nur noch Typparameter und die Datei
        }
    }
    return false;
}

// Meldet den Zugriff auf eine lokale Variable außerhalb des laufenden Lambdas
static w32
sem_lambda_einfang_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, BIS_text_t name)
{
    if (!sem_lambda_fängt_ein(semantik, name))
    {
        return false;
    }
    char text[384];
    snprintf(text, sizeof(text),
        "»%.*s« gehört zur umgebenden Routine; ein Lambda fängt nichts von selbst ein. Zähle den Namen auf, wo ein "
        "Vertrag erwartet wird: (…) mit (%.*s) { … }. Sonst übergib den Wert als Parameter.",
        (int)(name.größe < 80 ? name.größe : 80), name.daten, (int)(name.größe < 80 ? name.größe : 80), name.daten);
    spf_diagnostik_melden_fehler_routinenwert(speicher, semantik->diagnostik, spanne,
        sem_text_kopieren(speicher, text, (g64)strlen(text)));
    return true;
}

// Name in IR, Profil und Inspektor: `Lambda@datei.sss:12`, `Closure@datei.sss:12`
static BIS_text_t
sem_lambda_name(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* art, BIS_text_t schlüssel)
{
    BIS_text_t datei = spf_stelle_datei(&spanne.von);
    g64 anfang = 0;
    for (g64 i = 0; i < datei.größe; ++i)
    {
        if (datei.daten[i] == '/' || datei.daten[i] == '\\')
        {
            anfang = i + 1;
        }
    }
    g32 zeile = spf_stelle_text(&spanne.von).daten != NULL && spf_stelle_text(&spanne.von).größe > 0
        ? spf_quelle_position_aus_text(spf_stelle_text(&spanne.von), spanne.von.versatz).zeile
        : 0;
    char text[256];
    snprintf(text, sizeof(text), "%s@%.*s:%d", art,
        (int)(datei.größe - anfang < 200 ? datei.größe - anfang : 200),
        datei.daten != NULL ? datei.daten + anfang : "", (int)zeile);
    return sem_ausprägung_name_eindeutig(speicher, semantik, "routine:",
        sem_text_kopieren(speicher, text, (g64)strlen(text)), schlüssel);
}

static const char*
sem_lambda_verbot(const SYN_knoten_t* knoten)
{
    const SYN_ausdruck_t* a = knoten->ausdruck;
    if (!Anweisung_Gültig(a->routine.rumpf))
    {
        return "Dem Lambda fehlt der Rumpf: (x | G32) -> G32 { … }.";
    }
    if (a->routine.ist_export)
    {
        return "'#export' gilt nur für eine benannte Routine auf der obersten Ebene.";
    }
    if (a->routine.prozessor != 0)
    {
        return "'#prozessor' gilt nur für eine benannte Routine.";
    }
    if (bis_feld_anzahl(a->routine.wobei_schranken) > 0)
    {
        return "Ein Lambda ist nie generisch und nimmt keine 'wobei'-Schranken.";
    }
    for (g32 i = 0; i < bis_feld_anzahl(a->routine.parameter); ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(a->routine.parameter, i);
        if (Ausdruck_Gültig(p->deklaration->initialisierung))
        {
            return "Ein Parameter eines Lambdas hat keinen Standardwert: Beim Aufruf über den Wert gälte er nicht.";
        }
    }
    return NULL;
}

#include "spf/semantik_closure.c"

static void
sem_lambda_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    if (sem_closure_analysieren(speicher, semantik, knoten, erwartet))
    {
        return;
    }
    if (ausdruck->routine.lambda != NULL)
    {
        if (!ausdruck->routine.lambda_vorläufig)
        {
            knoten->datentyp = sem_routinenwert_typ(speicher, ausdruck->routine.lambda->datentyp);
            return;
        }
        ausdruck->routine.lambda->verworfen = true;
        ausdruck->routine.lambda = NULL;
    }

    char adresse[32];
    snprintf(adresse, sizeof(adresse), "%p:lambda", (void*)speicher->Anfordern(speicher, 8));
    BIS_text_t schlüssel = sem_text_kopieren(speicher, adresse, (g64)strlen(adresse));
    BIS_text_t name = sem_lambda_name(speicher, semantik, knoten->spanne, "Lambda", schlüssel);

    BIS_Feld(SYN_knoten_t) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, knoten->spanne, name));
    SYN_knoten_t* dekl = syn_deklaration_routine(
        speicher, knoten->spanne, namen, syn_spezifizierung_ungültig(speicher, knoten->spanne), knoten);
    dekl->deklaration->generik_parameter = ausdruck->routine.generik_parameter;

    const char* grund = sem_lambda_verbot(knoten);
    BIS_feld_t syn_parameter = ausdruck->routine.parameter;
    if (grund == NULL && bis_feld_anzahl(ausdruck->routine.generik_parameter) > 0)
    {
        grund = "Ein Lambda ist nie generisch: seine Parameter haben feste Typen.";
    }
    else if (grund == NULL && ausdruck->routine.ist_methode)
    {
        grund = "Ein Lambda ist keine Methode und nimmt kein »ego«.";
    }
    else if (grund == NULL && bis_feld_anzahl(syn_parameter) > 0 &&
        syn_parameter_ist_variadisch(bis_feld_zgr_element(syn_parameter, bis_feld_anzahl(syn_parameter) - 1)))
    {
        grund = "Ein Lambda ist nie variadisch: Über den Wert bündelt der Aufruf nichts. Nimm eine Folge »[]T«.";
    }
    grund = grund != NULL ? grund : sem_routine_kein_wert_grund(dekl);
    if (grund != NULL)
    {
        spf_diagnostik_melden_fehler_routinenwert(
            speicher, semantik->diagnostik, knoten->spanne, bis_text((char*)grund));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    SEM_datentyp_t* datentyp = sem_datentyp_routine(speicher, parameter, NULL, dekl);
    datentyp->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
    datentyp->ist_abgeschlossen = false;

    SEM_symbol_t* symbol = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    *symbol = sem_symbol_datentyp(speicher, knoten->spanne, SYM_ROUTINE, SYM_IN_BEHANDLUNG, name, datentyp);
    symbol->zone = spf_sem_zone(speicher, name, semantik->zone);
    symbol->zone->ist_lambda = true;
    symbol->knoten = dekl;
    datentyp->symbol = symbol;
    dekl->symbol = symbol;
    dekl->datentyp = datentyp;
    dekl->deklaration->symbol = symbol;
    ((SYN_knoten_t*)bis_feld_zgr_element(namen, 0))->symbol = symbol;

    SEM_monomorph_routine_t* eintrag = bis_sf_anfügen(speicher, &semantik->monomorph_routinen);
    *eintrag = (SEM_monomorph_routine_t)
    {
        .schlüssel = name,
        .cache_schlüssel = schlüssel,
        .deklaration = dekl,
        .symbol = symbol,
        .datentyp = datentyp,
        .verworfen = semantik->in_definitionsprüfung > 0, // übersetzt wird erst die Ausprägung
    };
    bis_tabelle_setzen(speicher, semantik->monomorph_routinen_cache, schlüssel, eintrag);
    ausdruck->routine.lambda = eintrag;
    ausdruck->routine.lambda_vorläufig = semantik->argumente_vorab > 0;

    sem_routine_signatur_vorbereiten(speicher, semantik, symbol, dekl);

    SEM_datentyp_t* vorher_offen = semantik->lambda_ohne_rückgabe;
    if (sem_ist_lambda_ohne_rückgabe(knoten))
    {
        SEM_datentyp_t* rückgabe = Datentyp_Gültig(erwartet) && erwartet->art == SPF_DATENTYP_ART_ROUTINE
            ? erwartet->routine.rückgabe
            : NULL;
        if (rückgabe != NULL && (rückgabe->art != SPF_DATENTYP_ART_EINHEIT || sem_routine_rückgaben_anzahl(erwartet) > 1))
        {
            BIS_Feld(SEM_datentyp_t*) rückgaben = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
            for (g32 i = 0; i < sem_routine_rückgaben_anzahl(erwartet); ++i)
            {
                SEM_datentyp_t* r = sem_routine_rückgabe(erwartet, i);
                bis_feld_zgr_hinzufügen(speicher, &rückgaben, &r);
            }
            datentyp->routine.rückgabe = rückgabe;
            sem_routine_rückgaben_setzen(speicher, datentyp, rückgaben);
        }
        else if (rückgabe == NULL)
        {
            semantik->lambda_ohne_rückgabe = datentyp;
        }
    }

    w32 vorher_unentschieden = semantik->unentschieden;
    semantik->unentschieden = false;
    sem_routine_analysieren(speicher, semantik, symbol, dekl);
    eintrag->verworfen = eintrag->verworfen || semantik->unentschieden;
    semantik->unentschieden = semantik->unentschieden || vorher_unentschieden;
    semantik->lambda_ohne_rückgabe = vorher_offen;
    symbol->status = SYM_BEHANDELT;

    knoten->datentyp = sem_routinenwert_typ(speicher, datentyp);
}
