// Generics, Vertraege (vertrag), Impl-Bloecke (impl), Typ-Aliase (typ) & Monomorphisierung
// Wird direkt von q/spf/semantik.c eingebunden (Unity-Build, kein globaler Zustand).

static SEM_datentyp_t* sem_generik_typ_instanziieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* vorlage_sym,
    BIS_Feld(SYN_knoten_t*) syn_args,
    SPF_spanne_t spanne);

static w32 sem_ist_generische_routine(const SYN_knoten_t* dekl);
static w32 sem_methode_als_vorlage(SEM_impl_eintrag_t* impl, SEM_symbol_t* symbol, SEM_zone_t* heimat);
static void sem_methode_generisch_vergleichen(BIS_speicher_t* speicher, SEM_t* semantik,
    const SEM_datentyp_vertrag_methode_t* vm, const SEM_impl_methode_t* methode, SEM_zone_t* vertrag_zone,
    SEM_zone_t* impl_zone);
static void sem_methode_definition_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* impl, const SEM_impl_methode_t* methode);
static w32 sem_enthält_generik_param(const SEM_datentyp_t* dt, g32 tiefe);
static w32 sem_hat_abhängiges_wenn(BIS_Feld(SYN_knoten_t*) liste);
static void sem_bedingt_flachlegen(BIS_speicher_t* speicher, SEM_t* semantik, BIS_Feld(SYN_knoten_t*)* liste);
static w32 sem_bedingt_entscheiden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, w32* wahr);
static w32 sem_vorlage_hat_abhängiges_wenn(const SYN_knoten_t* dekl);
static void sem_vorlage_flachlegen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* klon);
static void sem_meldungen_verwerfen(BIS_speicher_t* speicher, SEM_t* semantik, g32 ab, SPF_spanne_t spanne);

static SEM_monomorph_routine_t* sem_generik_routine_instanziieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* vorlage_sym,
    SEM_datentyp_t** typ_args,
    g64* konst_args,
    w32* ist_konst_mask,
    g32 arg_anzahl,
    SPF_spanne_t spanne);

static void sem_impl_für_typ_instanziieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_datentyp_t* ziel_typ);

static void sem_impl_eintrag_vorbereiten(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_impl_eintrag_t* impl,
    SEM_zone_t* extra_zone);

static void sem_impl_ausstehende_analysieren(BIS_speicher_t* speicher, SEM_t* semantik);
static void sem_schranke_merken(
    BIS_speicher_t* speicher, SEM_zone_t* zone, BIS_text_t name, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
static void sem_schranke_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne,
    SEM_datentyp_t* typ, SEM_datentyp_t* vertrag, BIS_text_t sonst);

static void sem_impl_eintrag_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_impl_eintrag_t* impl,
    SEM_zone_t* extra_zone);

static BIS_feld_t
sem_feld_klonen(BIS_speicher_t* speicher, BIS_feld_t quelle)
{
    BIS_feld_t ziel = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    g32 anz = bis_feld_anzahl(quelle);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* k = syn_knoten_klonen(speicher, bis_feld_zgr_element(quelle, i));
        if (k != NULL) bis_feld_zgr_hinzufügen(speicher, &ziel, k);
    }
    return ziel;
}

static BIS_text_t
sem_text_kopieren(BIS_speicher_t* speicher, const char* s, g64 len)
{
    char* buf = (char*)speicher->Anfordern(speicher, len + 1);
    if (len > 0)
    {
        memcpy(buf, s, (size_t)len);
    }
    buf[len] = '\0';
    return (BIS_text_t){ .daten = buf, .größe = len, .länge = 0 };
}

// Zwei Texte hintereinander, in voller Länge
static BIS_text_t
sem_texte_verbinden(BIS_speicher_t* speicher, BIS_text_t erster, BIS_text_t zweiter)
{
    g64 länge = (g64)erster.größe + (g64)zweiter.größe;
    char* buf = (char*)speicher->Anfordern(speicher, länge + 1);
    memcpy(buf, erster.daten, (size_t)erster.größe);
    memcpy(buf + erster.größe, zweiter.daten, (size_t)zweiter.größe);
    buf[länge] = '\0';
    return (BIS_text_t){ .daten = buf, .größe = länge, .länge = 0 };
}

// Hängt die Rückgaben von `routine` an `kopf` an: `G32` oder `(G32;Text)`
static BIS_text_t
sem_rückgaben_verbinden(
    BIS_speicher_t* speicher, BIS_text_t kopf, const SEM_datentyp_t* routine,
    BIS_text_t (*benennen)(BIS_speicher_t*, SEM_datentyp_t*))
{
    g32 anzahl = sem_routine_rückgaben_anzahl(routine);
    for (g32 i = 0; i < anzahl; ++i)
    {
        kopf = sem_texte_verbinden(speicher, kopf, bis_text(i > 0 ? ";" : anzahl > 1 ? "(" : ""));
        kopf = sem_texte_verbinden(speicher, kopf, benennen(speicher, sem_routine_rückgabe(routine, i)));
    }
    return anzahl > 1 ? sem_texte_verbinden(speicher, kopf, bis_text(")")) : kopf;
}

static BIS_text_t
sem_typ_kurzname(BIS_speicher_t* speicher, SEM_datentyp_t* dt)
{
    if (dt == NULL) return bis_text("?");
    // Die ganze Signatur: sonst fielen `Option[(D32) -> D32]` und `Option[(G32) -> G32]` zusammen
    if (dt->art == SPF_DATENTYP_ART_ROUTINE && !dt->ist_generisch_vorlage)
    {
        BIS_text_t name = bis_text(dt->routine.ist_c ? "fremd(" : "(");
        for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
        {
            SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
            name = sem_texte_verbinden(speicher, name, bis_text(i > 0 ? ";" : ""));
            name = sem_texte_verbinden(speicher, name, sem_typ_kurzname(speicher, p));
        }
        name = sem_texte_verbinden(speicher, name, bis_text(")->"));
        return sem_rückgaben_verbinden(speicher, name, dt, sem_typ_kurzname);
    }
    if (dt->monomorph_name.daten != NULL && dt->monomorph_name.größe > 0)
    {
        return dt->monomorph_name;
    }
    if (dt->symbol != NULL && dt->symbol->name.daten != NULL && dt->symbol->name.größe > 0)
    {
        return dt->symbol->name;
    }
    if (dt->art == SPF_DATENTYP_ART_ZEIGER && dt->zeiger.basis != NULL)
    {
        return sem_texte_verbinden(speicher, bis_text(dt->zeiger.ist_mehrfach ? "[*]" : "*"),
            sem_typ_kurzname(speicher, dt->zeiger.basis));
    }
    if (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.basis != NULL)
    {
        char anzahl[32] = "[]";
        if (dt->feld.anzahl >= 0)
        {
            snprintf(anzahl, sizeof(anzahl), "[%lld]", (long long)dt->feld.anzahl);
        }
        return sem_texte_verbinden(speicher, bis_text(anzahl), sem_typ_kurzname(speicher, dt->feld.basis));
    }
    if (dt->art == SPF_DATENTYP_ART_DYN && dt->dyn.vertrag != NULL)
    {
        return sem_texte_verbinden(speicher, bis_text("dyn_"), sem_typ_kurzname(speicher, dt->dyn.vertrag));
    }
    if (dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        return dt->generik_param.name;
    }
    return bis_text("typ");
}

// Teil des Zwischenspeicher-Schlüssels: hält verschiedene Typen gleichen Namens auseinander, etwa
// `P` aus einem Modul und ein eigenes `P`
static BIS_text_t
sem_typ_identität(BIS_speicher_t* speicher, SEM_datentyp_t* dt)
{
    if (dt == NULL) return bis_text("?");
    if (dt->art == SPF_DATENTYP_ART_ZEIGER && dt->zeiger.basis != NULL)
    {
        return sem_texte_verbinden(speicher, bis_text(dt->zeiger.ist_mehrfach ? "[*]" : "*"),
            sem_typ_identität(speicher, dt->zeiger.basis));
    }
    if (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.basis != NULL)
    {
        char anzahl[32];
        snprintf(anzahl, sizeof(anzahl), "[%lld]", (long long)dt->feld.anzahl);
        return sem_texte_verbinden(speicher, bis_text(anzahl), sem_typ_identität(speicher, dt->feld.basis));
    }
    if (dt->art == SPF_DATENTYP_ART_DYN && dt->dyn.vertrag != NULL)
    {
        return sem_texte_verbinden(speicher, bis_text("dyn "), sem_typ_identität(speicher, dt->dyn.vertrag));
    }
    if (dt->art == SPF_DATENTYP_ART_ROUTINE && !dt->ist_generisch_vorlage)
    {
        BIS_text_t name = bis_text(dt->routine.ist_c ? "fremd(" : "(");
        for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
        {
            SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
            name = sem_texte_verbinden(speicher, name, sem_typ_identität(speicher, p));
            name = sem_texte_verbinden(speicher, name, bis_text(";"));
        }
        name = sem_texte_verbinden(speicher, name, bis_text(")->"));
        return sem_rückgaben_verbinden(speicher, name, dt, sem_typ_identität);
    }
    // Zwei Routinen nennen ihren Typparameter oft gleich, verlangen von ihm aber anderes (sss-ckno)
    if (dt->art == SPF_DATENTYP_ART_GENERIK_PARAM && dt->generik_param.identität.größe > 0)
    {
        return dt->generik_param.identität;
    }
    // Benannte Typen unterscheidet ihr Symbol. `Umgebung` hat je Modul eine eigene Sicht
    if (dt->symbol != NULL && !dt->ist_umgebung &&
        (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
         dt->art == SPF_DATENTYP_ART_VARIANTE ||
         dt->art == SPF_DATENTYP_ART_AUFZÄHLUNG || dt->art == SPF_DATENTYP_ART_VERTRAG))
    {
        char adresse[32];
        int n = snprintf(adresse, sizeof(adresse), "%p", (void*)dt->symbol);
        return sem_text_kopieren(speicher, adresse, n > 0 ? (g64)n : 0);
    }
    return sem_typ_kurzname(speicher, dt);
}

static BIS_text_t
sem_typ_text_verbinden(
    BIS_speicher_t* speicher, const char* anfang, BIS_text_t mitte, const char* ende, BIS_text_t rest)
{
    BIS_text_t erg = sem_texte_verbinden(speicher, bis_text((char*)anfang), mitte);
    erg = sem_texte_verbinden(speicher, sem_texte_verbinden(speicher, erg, bis_text((char*)ende)), rest);
    return bis_text(erg.daten);
}

BIS_text_t
sem_typ_modulkennung(const SEM_datentyp_t* dt)
{
    return spf_sem_zone_modulkennung(
        dt->modul_zone != NULL ? dt->modul_zone : dt->symbol != NULL ? dt->symbol->zone : NULL);
}

w32
sem_gleiche_deklaration(const SEM_datentyp_t* a, const SEM_datentyp_t* b)
{
    return a == b || (a->deklaration != NULL && b->deklaration != NULL
        && a->deklaration->spanne.von.versatz == b->deklaration->spanne.von.versatz
        && bis_text_ist_gleich(spf_stelle_datei(&a->deklaration->spanne.von), spf_stelle_datei(&b->deklaration->spanne.von))
        && bis_text_ist_gleich(sem_typ_modulkennung(a), sem_typ_modulkennung(b)));
}

// Schreibweise eines Typs. Mit `schlüssel` unterscheidet sie auch gleichnamige Deklarationen und dieselbe
// Deklaration in verschiedenen Modulen, sodass jeder Typ genau eine Tabelle bekommt.
BIS_text_t
sem_typ_text(BIS_speicher_t* speicher, SEM_datentyp_t* dt, w32 schlüssel, g32 tiefe)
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
            return bis_text(sem_text_kopieren(speicher, puffer, n).daten);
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
            BIS_text_t element = sem_typ_text(speicher, basis, schlüssel, tiefe + 1);
            return sem_typ_text_verbinden(speicher, puffer, element, "", leer);
        }
        case SPF_DATENTYP_ART_ROUTINE:
        {
            BIS_text_t parameter = leer;
            for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
            {
                SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
                parameter = sem_typ_text_verbinden(speicher, "", parameter, i > 0 ? "; " : "",
                    sem_typ_text(speicher, p, schlüssel, tiefe + 1));
            }
            BIS_text_t rückgabe = leer;
            g32 rückgaben = sem_routine_rückgaben_anzahl(dt);
            for (g32 i = 0; rückgaben > 1 && i < rückgaben; ++i)
            {
                rückgabe = sem_typ_text_verbinden(speicher, i == 0 ? " -> (" : "", rückgabe, i > 0 ? "; " : "",
                    sem_typ_text(speicher, sem_routine_rückgabe(dt, i), schlüssel, tiefe + 1));
            }
            if (rückgaben > 1)
            {
                rückgabe = sem_typ_text_verbinden(speicher, "", rückgabe, ")", leer);
            }
            else if (dt->routine.rückgabe != NULL && dt->routine.rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
            {
                rückgabe = sem_typ_text_verbinden(speicher, " -> ",
                    sem_typ_text(speicher, dt->routine.rückgabe, schlüssel, tiefe + 1), "", leer);
            }
            return sem_typ_text_verbinden(speicher, dt->routine.ist_c ? "fremd (" : "(", parameter, ")", rückgabe);
        }
        case SPF_DATENTYP_ART_DYN:
            return sem_typ_text_verbinden(
                speicher, "dyn ", sem_typ_text(speicher, dt->dyn.vertrag, schlüssel, tiefe + 1), "", leer);
        case SPF_DATENTYP_ART_GENERIK_PARAM: // Platzhalter in einer Vertragsmethode
            return schlüssel
                ? sem_typ_text_verbinden(speicher, "Platzhalter:", dt->generik_param.name, "", leer)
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
        return sem_typ_text_verbinden(speicher, "", bis_text(sem_text_kopieren(speicher, puffer, n).daten), "", name);
    }
    int n = snprintf(puffer, sizeof(puffer), "@%lld:", (long long)vorlage->deklaration->spanne.von.versatz);
    BIS_text_t ort = sem_typ_text_verbinden(speicher, "", spf_stelle_datei(&vorlage->deklaration->spanne.von), "",
        sem_typ_text_verbinden(speicher, "", sem_typ_modulkennung(vorlage), "",
            bis_text(sem_text_kopieren(speicher, puffer, n).daten)));
    BIS_text_t erg = sem_typ_text_verbinden(speicher, "", ort, "", name);
    // Der Name nennt die Typargumente nur kurz: Gleichnamige aus verschiedenen Modulen fielen zusammen
    for (g32 i = 0; dt->generik_vorlage != NULL && i < bis_feld_anzahl(dt->generik_typ_args); ++i)
    {
        SEM_datentyp_t* arg = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i);
        if (arg != NULL)
        {
            erg = sem_typ_text_verbinden(speicher, "", erg, "<", sem_typ_text_verbinden(
                speicher, "", sem_typ_text(speicher, arg, true, tiefe + 1), ">", leer));
        }
    }
    return erg;
}

// `Adresse der Vorlage:Arg;Arg`
static BIS_text_t
sem_ausprägung_schlüssel(
    BIS_speicher_t* speicher,
    const void* vorlage,
    SEM_datentyp_t** typ_args,
    g64* konst_args,
    w32* ist_konst_mask,
    g32 anz)
{
    char zahl[32];
    int n = snprintf(zahl, sizeof(zahl), "%p:", vorlage);
    BIS_text_t schlüssel = sem_text_kopieren(speicher, zahl, n > 0 ? (g64)n : 0);
    for (g32 i = 0; i < anz; ++i)
    {
        BIS_text_t teil;
        if (ist_konst_mask != NULL && ist_konst_mask[i])
        {
            snprintf(zahl, sizeof(zahl), "%lld", (long long)konst_args[i]);
            teil = bis_text(zahl);
        }
        else
        {
            teil = sem_typ_identität(speicher, typ_args[i]);
        }
        schlüssel = sem_texte_verbinden(speicher, schlüssel, teil);
        schlüssel = sem_texte_verbinden(speicher, schlüssel, bis_text(";"));
    }
    return schlüssel;
}

// Der Name einer Ausprägung benennt sie im ganzen Programm (IR, `impl`): verschiedene Ausprägungen,
// die gleich heißen würden, bekommen `~2`, `~3` angehängt. Die Namen stehen im Zwischenspeicher der
// Typen, den sich alle Module teilen
static BIS_text_t
sem_ausprägung_name_eindeutig(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    char* art,
    BIS_text_t name,
    BIS_text_t schlüssel)
{
    for (g32 nummer = 1;; ++nummer)
    {
        BIS_text_t kandidat = name;
        if (nummer > 1)
        {
            char ende[16];
            snprintf(ende, sizeof(ende), "~%d", (int)nummer);
            kandidat = sem_texte_verbinden(speicher, name, bis_text(ende));
        }
        BIS_text_t eintrag = sem_texte_verbinden(speicher, bis_text(art), kandidat);
        const char* belegt = bis_tabelle_suchen(semantik->monomorph_typen_cache, eintrag);
        if (belegt == NULL)
        {
            bis_tabelle_setzen(speicher, semantik->monomorph_typen_cache, eintrag, (void*)schlüssel.daten);
            return kandidat;
        }
        if (strcmp(belegt, schlüssel.daten) == 0)
        {
            return kandidat;
        }
    }
}

// Längere Ausprägungsnamen werden gekürzt: `P[X; X]` verdoppelt sich je Ebene
#define SEM_MAX_AUSPRÄGUNGSNAME 400

// Ein Bool, das beim Erstellen feststeht: `wahr`, `unwahr`, eine Konstante `JA || wahr.` oder ein fester Parameter
static w32
sem_fester_bool(SEM_t* semantik, const SYN_knoten_t* knoten, g64* wert)
{
    while (knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }
    if (knoten == NULL)
    {
        return false;
    }
    if (knoten->wert != NULL && knoten->wert->art == BIS_WERT_ART_WAHRHEITSWERT)
    {
        *wert = knoten->wert->wert_w32 != 0;
        return true;
    }
    const SEM_symbol_t* symbol = knoten->symbol;
    if (symbol == NULL)
    {
        return false;
    }
    if (symbol == semantik->typen.symbol_wahr || symbol == semantik->typen.symbol_unwahr)
    {
        *wert = symbol == semantik->typen.symbol_wahr;
        return true;
    }
    if (symbol->hat_konst_wert && Datentyp_Gültig(symbol->datentyp) &&
        symbol->datentyp->art == SPF_DATENTYP_ART_BOOL)
    {
        *wert = symbol->konst_ganz_wert != 0;
        return true;
    }
    return symbol->konst_ausdruck != NULL && symbol->konst_ausdruck != knoten &&
        sem_fester_bool(semantik, symbol->konst_ausdruck, wert);
}

// `ja | Bool` in der Liste eines Typs, `?ja | Bool` in einer Routine
static w32
sem_generik_ist_bool(const SYN_generik_param_t* gp)
{
    return gp->ist_konst && gp->konst_typ != NULL && gp->konst_typ->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
        bis_text_ist_gleich(gp->konst_typ->spezifizierung->bezeichner.name, bis_text("Bool"));
}

// `Vorlage[Arg; …]`. Ein langer Name endet in einer Prüfsumme über den ganzen, denn er ist auch der
// Schlüssel im Zwischenspeicher der Ausprägungen
static BIS_text_t
sem_monomorph_name_bilden(
    BIS_speicher_t* speicher,
    BIS_text_t basis_name,
    BIS_Feld(SYN_generik_param_t*) gparams,
    SEM_datentyp_t** typ_args,
    g64* konst_args,
    w32* ist_konst_mask,
    g32 anz)
{
    BIS_text_t name = sem_texte_verbinden(speicher, basis_name, bis_text("["));
    for (g32 i = 0; i < anz; ++i)
    {
        char zahl[32];
        BIS_text_t teil;
        if (ist_konst_mask != NULL && ist_konst_mask[i] && i < bis_feld_anzahl(gparams) &&
            sem_generik_ist_bool(bis_feld_zgr_element(gparams, i)))
        {
            teil = bis_text(konst_args[i] != 0 ? SCHLÜSSELWORT_WAHR : SCHLÜSSELWORT_UNWAHR);
        }
        else if (ist_konst_mask != NULL && ist_konst_mask[i])
        {
            snprintf(zahl, sizeof(zahl), "%lld", (long long)konst_args[i]);
            teil = bis_text(zahl);
        }
        else
        {
            teil = sem_typ_kurzname(speicher, typ_args[i]);
        }
        if (i > 0)
        {
            name = sem_texte_verbinden(speicher, name, bis_text(";"));
        }
        name = sem_texte_verbinden(speicher, name, teil);
    }
    name = sem_texte_verbinden(speicher, name, bis_text("]"));
    if (name.größe <= SEM_MAX_AUSPRÄGUNGSNAME)
    {
        return name;
    }

    n64 summe = 14695981039346656037ULL; // FNV-1a
    for (g64 i = 0; i < name.größe; ++i)
    {
        summe = (summe ^ (n8)name.daten[i]) * 1099511628211ULL;
    }
    g64 schnitt = SEM_MAX_AUSPRÄGUNGSNAME - 24;
    while (schnitt > 0 && ((n8)name.daten[schnitt] & 0xC0) == 0x80)
    {
        schnitt -= 1; // nicht mitten in einem UTF-8-Zeichen
    }
    char ende[32];
    snprintf(ende, sizeof(ende), "~%016llx", (unsigned long long)summe);
    return sem_texte_verbinden(speicher, sem_text_kopieren(speicher, name.daten, schnitt), bis_text(ende));
}

// Misst, wie tief sich Typargumente schachteln: wie oft sich eine Vorlage entlang eines Pfads
// wiederholt, oder wie viele Zeiger, Felder und Routinentypen dort ineinander stecken
typedef struct
{
    const SEM_datentyp_t* nur; // nur diese Vorlage zählen; NULL: jede für sich
    const SEM_datentyp_t* pfad[SEM_MAX_GENERIK_SCHACHTELUNG * 2 + 2];
    g32 länge;
    g32 zeiger;
    g32 budget; // besuchte Knoten; `Paar[X; X]` verdoppelt sich je Ebene
    g32 tiefste;
} SEM_schachtelung_t;

static g32
sem_schachtelung_im_pfad(const SEM_schachtelung_t* m, const SEM_datentyp_t* vorlage)
{
    g32 anzahl = 0;
    for (g32 i = 0; i < m->länge; ++i)
    {
        anzahl += m->pfad[i] == vorlage ? 1 : 0;
    }
    return anzahl;
}

static void
sem_schachtelung_messen(SEM_schachtelung_t* m, const SEM_datentyp_t* dt, g32 ebene)
{
    if (dt == NULL)
    {
        return;
    }
    if (ebene > SEM_MAX_GENERIK_SCHACHTELUNG * 2 || --m->budget < 0)
    {
        m->tiefste = SEM_MAX_GENERIK_SCHACHTELUNG;
        return;
    }

    g32 gefunden = 0;
    if (dt->grenz_vorlage != NULL)
    {
        // Er steht für die nicht ausgelegte Kette seiner Vorlage
        if (m->nur == NULL || m->nur == dt->grenz_vorlage)
        {
            gefunden = dt->grenz_tiefe + sem_schachtelung_im_pfad(m, dt->grenz_vorlage);
        }
    }
    else if (dt->generik_vorlage != NULL)
    {
        w32 zählt = m->nur == NULL || m->nur == dt->generik_vorlage;
        if (zählt)
        {
            gefunden = 1 + sem_schachtelung_im_pfad(m, dt->generik_vorlage);
            m->pfad[m->länge++] = dt->generik_vorlage;
        }
        for (g32 i = 0; i < bis_feld_anzahl(dt->generik_typ_args) && m->budget >= 0; ++i)
        {
            sem_schachtelung_messen(
                m, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i), ebene + 1);
        }
        m->länge -= zählt ? 1 : 0;
    }
    else
    {
        SEM_datentyp_t* innen = NULL;
        switch (dt->art)
        {
            case SPF_DATENTYP_ART_ZEIGER: innen = dt->zeiger.basis; break;
            case SPF_DATENTYP_ART_FELD:   innen = dt->feld.basis; break;
            case SPF_DATENTYP_ART_DYN:    innen = dt->dyn.vertrag; break;
            case SPF_DATENTYP_ART_ROUTINE:
            {
                innen = dt->routine.rückgabe;
                m->zeiger += 1;
                for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
                {
                    sem_schachtelung_messen(
                        m, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i), ebene + 1);
                }
                for (g32 i = 1; i < sem_routine_rückgaben_anzahl(dt); ++i)
                {
                    sem_schachtelung_messen(m, sem_routine_rückgabe(dt, i), ebene + 1);
                }
                m->zeiger -= 1;
            } break;
            default: return;
        }
        m->zeiger += 1;
        gefunden = m->zeiger;
        sem_schachtelung_messen(m, innen, ebene + 1);
        m->zeiger -= 1;
    }
    m->tiefste = gefunden > m->tiefste ? gefunden : m->tiefste;
}

// Größte Tiefe über alle Typargumente; `nur` wie in `SEM_schachtelung_t`
static g32
sem_argumente_schachtelung(
    const SEM_datentyp_t* nur, SEM_datentyp_t** typ_args, const w32* ist_konst, g32 anzahl)
{
    SEM_schachtelung_t messung = { .nur = nur, .budget = 10000 };
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (ist_konst == NULL || !ist_konst[i])
        {
            sem_schachtelung_messen(&messung, typ_args[i], 0);
        }
    }
    return messung.tiefste;
}

// Darf diese neue Ausprägung mit Argumenten der Tiefe `tiefe` entstehen? Eine Routine oder ein Typ, der
// sich immer wieder tiefer geschachtelt selbst verlangt, liefe sonst, bis der Stapel überläuft
static w32
sem_ausprägung_erlaubt(
    BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t vorlage, g32 tiefe, SPF_spanne_t spanne)
{
    // Nach der Meldung reicht wenig Tiefe für den übrigen Code; Verzweigungen wüchsen sonst weiter
    if (semantik->generik_endlos && tiefe >= 4)
    {
        return false;
    }
    w32 zu_viele = bis_sf_anzahl(&semantik->monomorph_typen) >= SEM_MAX_AUSPRÄGUNGEN;
    if (tiefe < SEM_MAX_GENERIK_SCHACHTELUNG && !zu_viele)
    {
        return true;
    }
    if (semantik->generik_endlos)
    {
        return false;
    }

    semantik->generik_endlos = true;
    char text[320];
    if (zu_viele)
    {
        snprintf(text, sizeof(text),
            "Endlose generische Rekursion: mehr als %d Ausprägungen generischer Typen, zuletzt »%.*s«.",
            SEM_MAX_AUSPRÄGUNGEN, (int)vorlage.größe, vorlage.daten);
    }
    else
    {
        snprintf(text, sizeof(text),
            "Endlose generische Rekursion: »%.*s« verlangt sich mit immer tiefer geschachtelten "
            "Typargumenten (Grenze %d).",
            (int)vorlage.größe, vorlage.daten, SEM_MAX_GENERIK_SCHACHTELUNG);
    }
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text(kopie));
    return false;
}

// Steckt in `dt` eine Closure aus der Prüfung einer generischen Definition? Damit Ausgeprägtes wird nie übersetzt
static w32
sem_enthält_vorläufige_closure(const SEM_datentyp_t* dt, g32 tiefe)
{
    if (dt == NULL || tiefe > 16)
    {
        return false;
    }
    if (dt->ist_vorläufig)
    {
        return true;
    }
    if (dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return sem_enthält_vorläufige_closure(dt->zeiger.basis, tiefe + 1);
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        return sem_enthält_vorläufige_closure(dt->feld.basis, tiefe + 1);
    }
    for (g32 i = 0; dt->generik_vorlage != NULL && i < bis_feld_anzahl(dt->generik_typ_args); ++i)
    {
        if (sem_enthält_vorläufige_closure(
                *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i), tiefe + 1))
        {
            return true;
        }
    }
    return false;
}

static BIS_text_t
sem_methode_ir_name_bilden(
    BIS_speicher_t* speicher,
    SEM_datentyp_t* ziel_typ,
    SEM_datentyp_t* vertrag_typ,
    BIS_text_t methoden_name)
{
    BIS_text_t name = sem_texte_verbinden(speicher, sem_typ_kurzname(speicher, ziel_typ), bis_text("::"));
    if (vertrag_typ != NULL)
    {
        name = sem_texte_verbinden(speicher, name, sem_typ_kurzname(speicher, vertrag_typ));
        name = sem_texte_verbinden(speicher, name, bis_text("::"));
    }
    return sem_texte_verbinden(speicher, name, methoden_name);
}

static SEM_symbol_t*
sem_spezifizierung_modul_suchen(
    SEM_t* semantik,
    SEM_zone_t* zone,
    SYN_knoten_t* spez,
    w32 verweise_melden)
{
    if (spez == NULL || zone == NULL || spez->spezifizierung == NULL)
    {
        return NULL;
    }
    if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        if (bis_feld_anzahl(spez->spezifizierung->bezeichner.typ_argumente) > 0)
        {
            return NULL;
        }
        SEM_symbol_t* sym = spf_sem_zone_symbol_suchen(zone, spez->spezifizierung->bezeichner.name, true);
        if (sym != NULL && sym->art == SYM_MODUL && sym->zone != NULL)
        {
            if (verweise_melden)
            {
                sem_verweis(semantik, spez->spanne, sym);
            }
            return sym;
        }
        return NULL;
    }
    if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
    {
        if (Spezifizierung_Gültig(spez->spezifizierung->assoziiert.vertrag_spez) ||
            bis_feld_anzahl(spez->spezifizierung->assoziiert.typ_argumente) > 0)
        {
            return NULL;
        }
        SEM_symbol_t* basis = sem_spezifizierung_modul_suchen(
            semantik, zone, spez->spezifizierung->assoziiert.basis_spez, verweise_melden);
        if (basis == NULL || basis->zone == NULL)
        {
            return NULL;
        }
        SEM_symbol_t* sym = sem_modul_symbol(basis->zone, spez->spezifizierung->assoziiert.name);
        if (sym != NULL && sym->art == SYM_MODUL && sym->zone != NULL)
        {
            if (verweise_melden)
            {
                sem_verweis(semantik, spez->spanne, sym);
            }
            return sym;
        }
        return NULL;
    }
    return NULL;
}

static SEM_symbol_t*
sem_spezifizierung_symbol_suchen(SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* spez)
{
    if (spez == NULL || zone == NULL || spez->spezifizierung == NULL)
    {
        return NULL;
    }
    if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        return spf_sem_zone_symbol_suchen(zone, spez->spezifizierung->bezeichner.name, true);
    }
    if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT &&
        !Spezifizierung_Gültig(spez->spezifizierung->assoziiert.vertrag_spez))
    {
        SEM_symbol_t* modul = sem_spezifizierung_modul_suchen(
            semantik, zone, spez->spezifizierung->assoziiert.basis_spez, false);
        if (modul == NULL || modul->zone == NULL)
        {
            return NULL;
        }
        return sem_modul_symbol(modul->zone, spez->spezifizierung->assoziiert.name);
    }
    return NULL;
}

static w32
sem_spez_enthaelt_wert_ego(SYN_knoten_t* spez, w32 hinter_zeiger)
{
    if (!Spezifizierung_Gültig(spez)) return false;
    switch (spez->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            if (bis_text_ist_gleich(spez->spezifizierung->bezeichner.name, bis_text(SCHLÜSSELWORT_EGO_TYP)))
            {
                return !hinter_zeiger;
            }
            BIS_feld_t targs = spez->spezifizierung->bezeichner.typ_argumente;
            for (g32 i = 0; i < bis_feld_anzahl(targs); ++i)
            {
                SYN_knoten_t* a = bis_feld_zgr_element(targs, i);
                if (a->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG &&
                    sem_spez_enthaelt_wert_ego(a, false))
                {
                    return true;
                }
            }
            return false;
        }
        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
        {
            if (sem_spez_enthaelt_wert_ego(spez->spezifizierung->assoziiert.basis_spez, false))
            {
                return true;
            }
            BIS_feld_t targs = spez->spezifizierung->assoziiert.typ_argumente;
            for (g32 i = 0; i < bis_feld_anzahl(targs); ++i)
            {
                SYN_knoten_t* a = bis_feld_zgr_element(targs, i);
                if (a->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG &&
                    sem_spez_enthaelt_wert_ego(a, false))
                {
                    return true;
                }
            }
            return false;
        }
        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
            return sem_spez_enthaelt_wert_ego(spez->spezifizierung->zeiger.basis, true);
        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
            return sem_spez_enthaelt_wert_ego(spez->spezifizierung->feld.basis, false);
        default:
            return false;
    }
}

static void
sem_verweise_vertrag(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (semantik == NULL || semantik->verzeichnis == NULL || knoten == NULL || knoten->deklaration == NULL)
    {
        return;
    }
    const BIS_feld_t* block_generik = &knoten->deklaration->generik_parameter;
    for (g32 i = 0; i < bis_feld_anzahl(*block_generik); ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(*block_generik, i);
        sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne, SPF_NAME_TYPPARAMETER, NULL);
        sem_verweise_typ(semantik, gp->konst_typ, block_generik, 0);
        for (g32 s = 0; s < bis_feld_anzahl(gp->schranken); ++s)
        {
            sem_verweise_typ(semantik, bis_feld_zgr_element(gp->schranken, s), block_generik, 0);
        }
    }
    SYN_knoten_t* v_ausdr = knoten->deklaration->vertrag.ausdruck;
    if (v_ausdr == NULL || v_ausdr->art != AST_KNOTEN_AUSDRUCK_VERTRAG)
    {
        return;
    }
    BIS_feld_t super_list = v_ausdr->ausdruck->vertrag.super_verträge;
    for (g32 i = 0; i < bis_feld_anzahl(super_list); ++i)
    {
        sem_verweise_typ(semantik, bis_feld_zgr_element(super_list, i), block_generik, 0);
    }
    BIS_feld_t at_list = v_ausdr->ausdruck->vertrag.assoziierte_typen;
    for (g32 i = 0; i < bis_feld_anzahl(at_list); ++i)
    {
        SYN_vertrag_typ_t* vt = bis_feld_zgr_element(at_list, i);
        sem_verweis_auf(semantik, vt->name, vt->spanne, vt->spanne, SPF_NAME_TYP, NULL);
        for (g32 s = 0; s < bis_feld_anzahl(vt->schranken); ++s)
        {
            sem_verweise_typ(semantik, bis_feld_zgr_element(vt->schranken, s), block_generik, 0);
        }
    }
    BIS_feld_t m_list = v_ausdr->ausdruck->vertrag.methoden;
    for (g32 i = 0; i < bis_feld_anzahl(m_list); ++i)
    {
        SYN_knoten_t* m_dekl = bis_feld_zgr_element(m_list, i);
        if (m_dekl == NULL || m_dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE) continue;
        SYN_knoten_t* nk = bis_feld_zgr_element(m_dekl->deklaration->namen, 0);
        if (nk != NULL)
        {
            sem_verweis_auf(semantik, SynAusdr_Text(nk).wert, nk->spanne, nk->spanne, SPF_NAME_METHODE, NULL);
        }
        SYN_knoten_t* rausdr = m_dekl->deklaration->routine.ausdruck;
        if (rausdr == NULL) continue;
        // Eigene `?`-Parameter der Methode gelten neben denen des Vertrags
        BIS_feld_t eigene = m_dekl->deklaration->generik_parameter;
        BIS_Feld(SYN_generik_param_t*) alle = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
        const BIS_feld_t* generik = block_generik;
        if (bis_feld_anzahl(eigene) > 0)
        {
            for (g32 g = 0; g < bis_feld_anzahl(*block_generik); ++g)
            {
                bis_feld_zgr_hinzufügen(speicher, &alle, bis_feld_zgr_element(*block_generik, g));
            }
            for (g32 g = 0; g < bis_feld_anzahl(eigene); ++g)
            {
                bis_feld_zgr_hinzufügen(speicher, &alle, bis_feld_zgr_element(eigene, g));
            }
            generik = &alle;
        }
        for (g32 g = 0; g < bis_feld_anzahl(eigene); ++g)
        {
            SYN_generik_param_t* gp = bis_feld_zgr_element(eigene, g);
            sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne,
                gp->ist_konst ? SPF_NAME_PARAMETER : SPF_NAME_TYPPARAMETER, NULL);
            sem_verweise_typ(semantik, gp->konst_typ, generik, 0);
            for (g32 s = 0; s < bis_feld_anzahl(gp->schranken); ++s)
            {
                sem_verweise_typ(semantik, bis_feld_zgr_element(gp->schranken, s), generik, 0);
            }
        }
        BIS_feld_t params = rausdr->ausdruck->routine.parameter;
        for (g32 p = 0; p < bis_feld_anzahl(params); ++p)
        {
            SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
            if (pk == NULL || pk->deklaration == NULL) continue;
            for (g32 n = 0; n < bis_feld_anzahl(pk->deklaration->namen); ++n)
            {
                SYN_knoten_t* pnk = bis_feld_zgr_element(pk->deklaration->namen, n);
                if (pnk != NULL)
                {
                    sem_verweis_auf(semantik, SynAusdr_Text(pnk).wert, pnk->spanne, pnk->spanne, SPF_NAME_PARAMETER, NULL);
                }
            }
            sem_verweise_typ(semantik, pk->deklaration->spezifizierung, generik, 0);
        }
        sem_verweise_typ(semantik, rausdr->ausdruck->routine.rückgabe, generik, 0);
        BIS_feld_t rlist = rausdr->ausdruck->routine.rückgaben;
        for (g32 r = 0; r < bis_feld_anzahl(rlist); ++r)
        {
            SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(rlist, r);
            if (re->name.größe > 0)
            {
                sem_verweis_auf(semantik, re->name, re->spanne, re->spanne, SPF_NAME_PARAMETER, NULL);
            }
            sem_verweise_typ(semantik, re->spezifizierung, generik, 0);
        }
    }
}

// Die Zone, in der die Typnamen in `vertrag` gelten: sein Modul, dazu seine gebundenen Parameter (`T` in `Lesbar[G32]`)
static SEM_zone_t*
sem_vertrag_heimat(SEM_t* semantik, const SEM_datentyp_t* vertrag)
{
    return vertrag->bindungs_zone != NULL ? vertrag->bindungs_zone
        : vertrag->modul_zone != NULL ? vertrag->modul_zone : semantik->global;
}

static void
sem_ober_tabelle_aufnehmen(BIS_speicher_t* speicher, SEM_datentyp_t* vertrag, SEM_datentyp_t* ober)
{
    if (ober == vertrag || !ober->vertrag.ist_objektsicher || sem_dyn_ober_platz(vertrag, ober) >= 0)
    {
        return;
    }
    bis_feld_zgr_hinzufügen(speicher, &vertrag->vertrag.ober_tabellen, &ober);
}

void
sem_vertrag_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SYN_knoten_t* knoten)
{
    if (symbol == NULL || knoten == NULL || knoten->art != AST_KNOTEN_DEKLARATION_VERTRAG)
    {
        return;
    }

    sem_verweise_vertrag(speicher, semantik, knoten);

    SEM_datentyp_t* dt = symbol->datentyp;
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_VERTRAG ||
        dt->status == SPF_DATENTYP_STATUS_BEHANDELT || dt->ist_generisch_vorlage)
    {
        return;
    }

    if (dt->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }
    dt->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;

    SEM_zone_t* vorher_zone = semantik->zone;
    if (dt->bindungs_zone != NULL)
    {
        semantik->zone = dt->bindungs_zone;
    }
    else if (dt->modul_zone != NULL)
    {
        semantik->zone = dt->modul_zone;
    }

    SYN_knoten_t* v_ausdr = knoten->deklaration->vertrag.ausdruck;
    if (v_ausdr == NULL || v_ausdr->art != AST_KNOTEN_AUSDRUCK_VERTRAG)
    {
        semantik->zone = vorher_zone;
        dt->status = SPF_DATENTYP_STATUS_BEHANDELT;
        dt->ist_abgeschlossen = true;
        return;
    }

    // 1. Super-Vertraege aufloesen
    BIS_feld_t super_list = v_ausdr->ausdruck->vertrag.super_verträge;
    for (g32 i = 0; i < bis_feld_anzahl(super_list); ++i)
    {
        SYN_knoten_t* sv_spez = bis_feld_zgr_element(super_list, i);
        SEM_datentyp_t* sv_dt = sem_spezifizierung_analysieren(speicher, semantik, sv_spez);
        if (!Datentyp_Gültig(sv_dt) || sv_dt->art != SPF_DATENTYP_ART_VERTRAG)
        {
            spf_diagnostik_melden_fehler_vertrag(
                speicher, semantik->diagnostik, sv_spez->spanne,
                bis_text("Super-Vertrag muss ein gültiger vertrag-Typ sein."));
            continue;
        }
        if (sv_dt->symbol != NULL && sv_dt->deklaration != NULL)
        {
            sem_vertrag_analysieren(speicher, semantik, sv_dt->symbol, sv_dt->deklaration);
        }
        if (sv_dt->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
        {
            continue; // ein Kreis, schon gemeldet: Wer den Oberverträgen folgt, soll nicht darin hängen bleiben
        }
        bis_feld_zgr_hinzufügen(speicher, &dt->vertrag.super_verträge, &sv_dt);
    }

    // 2. Assoziierte Typen registrieren
    BIS_feld_t at_list = v_ausdr->ausdruck->vertrag.assoziierte_typen;
    for (g32 i = 0; i < bis_feld_anzahl(at_list); ++i)
    {
        SYN_vertrag_typ_t* vt = bis_feld_zgr_element(at_list, i);
        SEM_datentyp_vertrag_typ_t* sem_vt = speicher->Anfordern(speicher, sizeof(SEM_datentyp_vertrag_typ_t));
        memset(sem_vt, 0, sizeof(SEM_datentyp_vertrag_typ_t));
        sem_vt->name = vt->name;
        sem_vt->schranken = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
        for (g32 s = 0; s < bis_feld_anzahl(vt->schranken); ++s)
        {
            SYN_knoten_t* sc = bis_feld_zgr_element(vt->schranken, s);
            SEM_datentyp_t* sc_dt = sem_spezifizierung_analysieren(speicher, semantik, sc);
            if (Datentyp_Gültig(sc_dt) && sc_dt->art == SPF_DATENTYP_ART_VERTRAG)
            {
                bis_feld_zgr_hinzufügen(speicher, &sem_vt->schranken, &sc_dt);
            }
        }
        bis_feld_zgr_hinzufügen(speicher, &dt->vertrag.assoziierte_typen, sem_vt);
    }

    // 3. Assoziierte Konstanten uebernehmen
    dt->vertrag.assoziierte_konstanten = v_ausdr->ausdruck->vertrag.assoziierte_konstanten;

    // 4. Methoden erfassen & Objektsicherheit pruefen
    dt->vertrag.ist_objektsicher = true;
    BIS_feld_t m_list = v_ausdr->ausdruck->vertrag.methoden;
    g32 vtable_idx = 0;
    for (g32 i = 0; i < bis_feld_anzahl(m_list); ++i)
    {
        SYN_knoten_t* m_dekl = bis_feld_zgr_element(m_list, i);
        if (m_dekl == NULL || m_dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE) continue;

        SYN_knoten_t* nk = bis_feld_zgr_element(m_dekl->deklaration->namen, 0);
        BIS_text_t mname = SynAusdr_Text(nk).wert;
        SYN_knoten_t* rausdr = m_dekl->deklaration->routine.ausdruck;

        SEM_datentyp_vertrag_methode_t* vm = speicher->Anfordern(speicher, sizeof(SEM_datentyp_vertrag_methode_t));
        memset(vm, 0, sizeof(SEM_datentyp_vertrag_methode_t));
        vm->name = mname;
        vm->deklaration = m_dekl;
        sem_standardwerte_herkunft_merken(m_dekl, semantik->zone);
        vm->hat_standard_rumpf = (rausdr != NULL && Anweisung_Gültig(rausdr->ausdruck->routine.rumpf));
        vm->ist_methode = (rausdr != NULL && rausdr->ausdruck->routine.ist_methode);
        vm->ego_ist_zeiger = (rausdr != NULL && rausdr->ausdruck->routine.ego_ist_zeiger);
        vm->vtable_index = vtable_idx++;

        // Objektsicherheits-Pruefungen fuer dyn Vertrag
        if (bis_feld_anzahl(m_dekl->deklaration->generik_parameter) > 0)
        {
            dt->vertrag.ist_objektsicher = false;
            dt->vertrag.objektsicher_grund = bis_text("Vertrag enthält generische Methode und ist nicht objektsicher für dyn.");
        }
        else if (!vm->ist_methode || !vm->ego_ist_zeiger)
        {
            dt->vertrag.ist_objektsicher = false;
            dt->vertrag.objektsicher_grund = bis_text("Vertrag mit Wert-ego oder statischer Methode ist nicht objektsicher für dyn.");
        }
        else if (rausdr != NULL)
        {
            BIS_feld_t params = rausdr->ausdruck->routine.parameter;
            for (g32 p = 1; p < bis_feld_anzahl(params); ++p)
            {
                SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
                if (sem_spez_enthaelt_wert_ego(pk->deklaration->spezifizierung, false))
                {
                    dt->vertrag.ist_objektsicher = false;
                    dt->vertrag.objektsicher_grund = bis_text("Vertrag mit by-value Ego im Parameter ist nicht objektsicher für dyn.");
                }
            }
            if (sem_spez_enthaelt_wert_ego(rausdr->ausdruck->routine.rückgabe, false))
            {
                dt->vertrag.ist_objektsicher = false;
                dt->vertrag.objektsicher_grund = bis_text("Vertrag mit by-value Ego als Rückgabetyp ist nicht objektsicher für dyn.");
            }
            BIS_feld_t rlist = rausdr->ausdruck->routine.rückgaben;
            for (g32 r = 0; r < bis_feld_anzahl(rlist); ++r)
            {
                SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(rlist, r);
                if (sem_spez_enthaelt_wert_ego(re->spezifizierung, false))
                {
                    dt->vertrag.ist_objektsicher = false;
                    dt->vertrag.objektsicher_grund = bis_text("Vertrag mit by-value Ego in Mehrfach-Rückgabe ist nicht objektsicher für dyn.");
                }
            }
        }

        sem_verweis_auf(semantik, mname, nk->spanne, nk->spanne, SPF_NAME_METHODE, NULL);
        bis_feld_zgr_hinzufügen(speicher, &dt->vertrag.methoden, vm);
    }

    // 5. Oberverträge für die Methodentabelle; die Listen der direkten stehen schon fest
    for (g32 i = 0; i < bis_feld_anzahl(dt->vertrag.super_verträge); ++i)
    {
        SEM_datentyp_t* ober = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->vertrag.super_verträge, i);
        sem_ober_tabelle_aufnehmen(speicher, dt, ober);
        for (g32 k = 0; k < bis_feld_anzahl(ober->vertrag.ober_tabellen); ++k)
        {
            sem_ober_tabelle_aufnehmen(speicher, dt, *(SEM_datentyp_t**)bis_feld_zgr_element(ober->vertrag.ober_tabellen, k));
        }
    }

    semantik->zone = vorher_zone;
    dt->status = SPF_DATENTYP_STATUS_BEHANDELT;
    dt->ist_abgeschlossen = true;
}

g32
sem_dyn_ober_platz(const SEM_datentyp_t* vertrag, const SEM_datentyp_t* ober)
{
    if (vertrag == NULL || ober == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG)
    {
        return -1;
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.ober_tabellen); ++i)
    {
        if (*(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.ober_tabellen, i) == ober)
        {
            return bis_feld_anzahl(vertrag->vertrag.methoden) + i;
        }
    }
    return -1;
}

// Eine Methode, die ein Vertrag selbst oder über seine Oberverträge verlangt
typedef struct SEM_vertrag_fund_t
{
    SEM_datentyp_t* vertrag; // der sie deklariert
    SEM_datentyp_vertrag_methode_t* methode; // NULL: keine gefunden
    SEM_datentyp_t* anderer; // ein zweiter Obervertrag mit einer Methode dieses Namens, sonst NULL
} SEM_vertrag_fund_t;

// Eine eigene Methode verdeckt die der Oberverträge. Derselbe Vertrag auf zwei Wegen zählt einmal. Für mehrere Schranken
// nacheinander mit demselben `erg` rufen: Es sammelt weiter
static void
sem_vertrag_methode_suchen(SEM_datentyp_t* vertrag, BIS_text_t name, SEM_vertrag_fund_t* erg)
{
    if (vertrag == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG)
    {
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.methoden); ++i)
    {
        SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        if (!bis_text_ist_gleich(vm->name, name))
        {
            continue;
        }
        if (erg->methode == NULL)
        {
            erg->vertrag = vertrag;
            erg->methode = vm;
        }
        else if (erg->vertrag != vertrag)
        {
            erg->anderer = vertrag;
        }
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge) && erg->anderer == NULL; ++i)
    {
        sem_vertrag_methode_suchen(*(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i), name, erg);
    }
}

// Warum `*dyn` die gefundene Methode eines Obervertrags nicht rufen kann
static void
sem_dyn_methode_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, BIS_text_t name, const SEM_vertrag_fund_t* gefunden)
{
    BIS_text_t v = sem_typ_kurzname(speicher, gefunden->vertrag);
    char puffer[512];
    int n;
    if (gefunden->anderer != NULL)
    {
        BIS_text_t w = sem_typ_kurzname(speicher, gefunden->anderer);
        n = snprintf(puffer, sizeof(puffer),
            "Mehrdeutiger Methodenaufruf: »%.*s« steht in den Oberverträgen »%.*s« und »%.*s«. Wandle vorher in einen "
            "davon um: x | *dyn %.*s = …",
            (int)name.größe, name.daten, (int)v.größe, v.daten, (int)w.größe, w.daten, (int)v.größe, v.daten);
    }
    else
    {
        BIS_text_t grund = gefunden->vertrag->vertrag.objektsicher_grund;
        n = snprintf(puffer, sizeof(puffer),
            "»%.*s« steht im Obervertrag »%.*s«, und den gibt es nicht als dyn: %.*s",
            (int)name.größe, name.daten, (int)v.größe, v.daten, (int)grund.größe, grund.daten);
    }
    spf_diagnostik_melden_fehler_vertrag(speicher, semantik->diagnostik, spanne,
        sem_text_kopieren(speicher, puffer, n > 0 ? (g64)strlen(puffer) : 0));
}

static w32
sem_vertrag_hat_super(SEM_datentyp_t* vertrag, SEM_datentyp_t* ziel_super)
{
    if (vertrag == NULL || ziel_super == NULL) return false;
    if (vertrag == ziel_super) return true;
    if (vertrag->art != SPF_DATENTYP_ART_VERTRAG) return false;
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        SEM_datentyp_t* sv = *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i);
        if (sem_vertrag_hat_super(sv, ziel_super)) return true;
    }
    return false;
}

static w32
sem_datentyp_ist_gleich_nominal(SEM_datentyp_t* a, SEM_datentyp_t* b)
{
    if (a == NULL || b == NULL) return false;
    if (a == b) return true;
    if (a->art != b->art) return false;
    if (a->symbol != NULL && b->symbol != NULL && a->symbol == b->symbol) return true;
    if (a->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return sem_datentyp_ist_gleich_nominal(a->zeiger.basis, b->zeiger.basis);
    }
    if (a->art == SPF_DATENTYP_ART_FELD)
    {
        return a->feld.anzahl == b->feld.anzahl &&
               sem_datentyp_ist_gleich_nominal(a->feld.basis, b->feld.basis);
    }
    if (a->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        return bis_text_ist_gleich(a->generik_param.name, b->generik_param.name);
    }
    return false;
}

SEM_impl_eintrag_t*
sem_impl_suchen(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (semantik == NULL || typ == NULL) return NULL;
    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->ziel_typ == NULL) continue;
        if (imp->vertrag_typ == vertrag && sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ))
        {
            return imp;
        }
    }
    return NULL;
}

w32
sem_typ_implementiert_vertrag(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (semantik == NULL || typ == NULL || vertrag == NULL) return false;
    if (typ->art == SPF_DATENTYP_ART_UNGÜLTIG || vertrag->art == SPF_DATENTYP_ART_UNGÜLTIG) return true;

    // Generik-Typparameter prueft seine Schranken (inkl. Super-Vertraege)
    if (typ->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        for (g32 i = 0; i < bis_feld_anzahl(typ->generik_param.schranken); ++i)
        {
            SEM_datentyp_t* sc = *(SEM_datentyp_t**)bis_feld_zgr_element(typ->generik_param.schranken, i);
            if (sem_vertrag_hat_super(sc, vertrag)) return true;
        }
        return false;
    }

    if (sem_impl_suchen(semantik, typ, vertrag) != NULL || sem_vertrag_erben(semantik, typ, vertrag) != NULL)
    {
        return true;
    }

    // Auch ueber Sub-Vertrag pruefen, falls direkter impl fuer einen Sub-Vertrag existiert
    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->ziel_typ == NULL || imp->vertrag_typ == NULL) continue;
        if (sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ) &&
            sem_vertrag_hat_super(imp->vertrag_typ, vertrag))
        {
            return true;
        }
    }

    return false;
}

// Ein Typ mit Einbettungen kann einen Vertrag erben und einen Obervertrag nicht, wenn den mehrere Basen erfüllen. Für
// `*dyn` fehlt dann eine Methodentabelle. Wer `impl` selbst schreibt, bekommt Fehlendes in sem_super_verträge_prüfen gemeldet
static w32
sem_dyn_tabellen_vorhanden(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (!semantik->impls_erfasst || !sem_einbettung_ist_verbund(typ) || !sem_hat_einbettung(typ))
    {
        return true;
    }
    const SEM_impl_eintrag_t* impl = sem_impl_suchen(semantik, typ, vertrag);
    for (g32 i = 0; impl != NULL && impl->geerbt_feld.größe > 0 && i < bis_feld_anzahl(vertrag->vertrag.ober_tabellen); ++i)
    {
        SEM_datentyp_t* ober = *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.ober_tabellen, i);
        if (sem_impl_suchen(semantik, typ, ober) == NULL)
        {
            return false;
        }
    }
    return impl != NULL;
}

w32
sem_typ_kompatibel_mit_dyn(SEM_t* semantik, SEM_datentyp_t* ziel, SEM_datentyp_t* quelle, w32 implizit)
{
    if (sem_datentypen_kompatibel(ziel, quelle, implizit))
    {
        return true;
    }
    // `*dyn V` wird zu `*dyn` eines Obervertrags (k/contracts-impl-generics.md 2.3)
    if (sem_datentyp_ist_dyn_zeiger(ziel) && sem_datentyp_ist_dyn_zeiger(quelle))
    {
        return sem_dyn_ober_platz(quelle->zeiger.basis->dyn.vertrag, ziel->zeiger.basis->dyn.vertrag) >= 0;
    }
    // `*T` wird zu `Selbst/Beliebig`; `nichts` (`*Einheit`) und `*dyn` nicht
    if (sem_datentyp_ist_beliebig(ziel) && quelle != NULL && quelle->art == SPF_DATENTYP_ART_ZEIGER &&
        !quelle->zeiger.ist_mehrfach && quelle->zeiger.basis != NULL &&
        quelle->zeiger.basis->art != SPF_DATENTYP_ART_DYN &&
        quelle->zeiger.basis->art != SPF_DATENTYP_ART_EINHEIT)
    {
        return true;
    }
    if (sem_datentyp_ist_dyn_zeiger(ziel) &&
        quelle != NULL && quelle->art == SPF_DATENTYP_ART_ZEIGER &&
        quelle->zeiger.basis != NULL)
    {
        SEM_datentyp_t* vertrag = ziel->zeiger.basis->dyn.vertrag;
        if (vertrag != NULL && vertrag->art == SPF_DATENTYP_ART_VERTRAG &&
            vertrag->vertrag.ist_objektsicher &&
            sem_typ_implementiert_vertrag(semantik, quelle->zeiger.basis, vertrag) &&
            sem_dyn_tabellen_vorhanden(semantik, quelle->zeiger.basis, vertrag))
        {
            return true;
        }
    }
    return false;
}

static SEM_impl_methode_t*
sem_impl_methode_in_eintrag_suchen(SEM_impl_eintrag_t* imp, BIS_text_t name)
{
    if (imp == NULL) return NULL;
    n64 anz = bis_sf_anzahl(&imp->methoden);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_methode_t* m = bis_sf_element(&imp->methoden, i);
        if (bis_text_ist_gleich(m->name, name))
        {
            return m;
        }
    }
    return NULL;
}

static SEM_impl_methode_t*
sem_methode_für_typ_suchen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_datentyp_t* typ,
    BIS_text_t name,
    SEM_datentyp_t* vertrag_filter,
    SEM_impl_eintrag_t** out_impl,
    w32* out_mehrdeutig)
{
    if (out_impl != NULL) *out_impl = NULL;
    if (out_mehrdeutig != NULL) *out_mehrdeutig = false;
    if (semantik == NULL || typ == NULL) return NULL;

    // Bei monomorphisierten generischen Typen ggf. generische impl-Vorlagen instanziieren
    if (typ->generik_vorlage != NULL)
    {
        sem_impl_für_typ_instanziieren(speicher, semantik, typ);
    }

    // 1. Wenn Vertrag explizit vorgegeben (UFCS: Vertrag/Methode oder (Typ als Vertrag)/Methode)
    if (vertrag_filter != NULL)
    {
        SEM_impl_eintrag_t* imp = sem_impl_suchen(semantik, typ, vertrag_filter);
        if (imp == NULL)
        {
            imp = sem_vertrag_erben(semantik, typ, vertrag_filter);
        }
        if (imp != NULL)
        {
            SEM_impl_methode_t* m = sem_impl_methode_in_eintrag_suchen(imp, name);
            if (m != NULL)
            {
                if (out_impl != NULL) *out_impl = imp;
                return m;
            }
        }
        return NULL;
    }

    // 2. Zuerst inhaerente impls durchsuchen
    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->vertrag_typ != NULL || imp->ziel_typ == NULL) continue;
        if (sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ))
        {
            SEM_impl_methode_t* m = sem_impl_methode_in_eintrag_suchen(imp, name);
            if (m != NULL)
            {
                if (out_impl != NULL) *out_impl = imp;
                return m;
            }
        }
    }

    // 3. Dann Vertrags-impls durchsuchen (Mehrdeutigkeit erkennen!)
    SEM_impl_methode_t* treffer = NULL;
    SEM_impl_eintrag_t* treffer_imp = NULL;
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->vertrag_typ == NULL || imp->ziel_typ == NULL) continue;
        // `d/M()` findet geerbte Methoden über `d/basis`; hier überdeckten sie die eigenen
        if (imp->geerbt_feld.größe > 0) continue;
        if (sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ))
        {
            SEM_impl_methode_t* m = sem_impl_methode_in_eintrag_suchen(imp, name);
            if (m != NULL)
            {
                if (treffer != NULL)
                {
                    if (out_mehrdeutig != NULL) *out_mehrdeutig = true;
                    return NULL;
                }
                treffer = m;
                treffer_imp = imp;
            }
        }
    }

    if (out_impl != NULL) *out_impl = treffer_imp;
    return treffer;
}

// Sucht eine Methode eines (auch importierten oder generischen) Vertrags über den Vertragsnamen.
// Wenn `vertrag_typ_arg0 != NULL`, wird ein generischer Vertrag `Name[Arg0]` gesucht (z. B. `Aus[Q]`, `MitIndex[S]`).
static SEM_impl_methode_t*
sem_vertrag_methode_nach_name_suchen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_datentyp_t* typ,
    BIS_text_t vertrag_name,
    SEM_datentyp_t* vertrag_typ_arg0,
    w32 implizit_arg0,
    BIS_text_t methode_name,
    SEM_impl_eintrag_t** out_impl)
{
    if (out_impl != NULL) *out_impl = NULL;
    if (semantik == NULL || typ == NULL) return NULL;
    if (typ->generik_vorlage != NULL)
    {
        sem_impl_für_typ_instanziieren(speicher, semantik, typ);
    }

    SEM_impl_methode_t* weich_treffer = NULL;
    SEM_impl_eintrag_t* weich_imp = NULL;
    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->verworfen || imp->ziel_typ == NULL || imp->vertrag_typ == NULL)
        {
            continue;
        }
        if (!sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ))
        {
            continue;
        }
        SEM_datentyp_t* vt = imp->vertrag_typ;
        w32 exakt = false;
        if (vertrag_typ_arg0 == NULL)
        {
            if (vt->generik_vorlage != NULL) continue;
            if (vt->symbol == NULL || !bis_text_ist_gleich(vt->symbol->name, vertrag_name)) continue;
            exakt = true;
        }
        else
        {
            if (vt->generik_vorlage == NULL || vt->generik_vorlage->symbol == NULL) continue;
            if (!bis_text_ist_gleich(vt->generik_vorlage->symbol->name, vertrag_name)) continue;
            if (bis_feld_anzahl(vt->generik_typ_args) < 1) continue;
            SEM_datentyp_t* arg0 = *(SEM_datentyp_t**)bis_feld_zgr_element(vt->generik_typ_args, 0);
            if (sem_datentyp_ist_gleich_nominal(arg0, vertrag_typ_arg0))
            {
                exakt = true;
            }
            else if (!implizit_arg0 || !sem_datentypen_kompatibel(arg0, vertrag_typ_arg0, true))
            {
                continue;
            }
        }
        SEM_impl_methode_t* m = sem_impl_methode_in_eintrag_suchen(imp, methode_name);
        // Operatoren, Index, Iteration und dergleichen rufen nur Methoden mit fester Signatur
        if (m == NULL || sem_ist_generische_routine(m->deklaration)) continue;
        if (exakt)
        {
            if (out_impl != NULL) *out_impl = imp;
            return m;
        }
        if (weich_treffer == NULL)
        {
            weich_treffer = m;
            weich_imp = imp;
        }
    }
    // Erbt der Typ den Vertrag erst jetzt, noch einmal von vorn
    if (weich_treffer == NULL && sem_vertrag_nach_name_erben(speicher, semantik, typ, vertrag_name))
    {
        return sem_vertrag_methode_nach_name_suchen(
            speicher, semantik, typ, vertrag_name, vertrag_typ_arg0, implizit_arg0, methode_name, out_impl);
    }
    if (out_impl != NULL) *out_impl = weich_imp;
    return weich_treffer;
}

static SEM_datentyp_t*
sem_assoz_typ_suchen(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag, BIS_text_t name)
{
    if (semantik == NULL || typ == NULL) return NULL;

    // 1. Wenn wir gerade in einem impl-Block sind und typ == Ego
    if (semantik->aktuelles_impl != NULL && semantik->aktuelles_ego_typ != NULL &&
        sem_datentyp_ist_gleich_nominal(typ, semantik->aktuelles_ego_typ))
    {
        n64 anz = bis_sf_anzahl(&semantik->aktuelles_impl->assoziierte_typen);
        for (n64 i = 0; i < anz; ++i)
        {
            SEM_impl_assoz_typ_t* at = bis_sf_element(&semantik->aktuelles_impl->assoziierte_typen, i);
            if (bis_text_ist_gleich(at->name, name)) return at->datentyp;
        }
    }

    // 2. Alle passenden impls durchsuchen
    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->ziel_typ == NULL) continue;
        if (vertrag != NULL && imp->vertrag_typ != vertrag) continue;
        if (sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ))
        {
            for (n64 a = 0; a < bis_sf_anzahl(&imp->assoziierte_typen); ++a)
            {
                SEM_impl_assoz_typ_t* at = bis_sf_element(&imp->assoziierte_typen, a);
                if (bis_text_ist_gleich(at->name, name)) return at->datentyp;
            }
        }
    }

    // Von genau einer Basis geerbt
    SEM_datentyp_t* geerbt = NULL;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(typ); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(typ, i);
        SEM_datentyp_t* t = feld->ist_eingebettet
            ? sem_assoz_typ_suchen(semantik, feld->datentyp, vertrag, name) : NULL;
        if (t != NULL && geerbt != NULL)
        {
            return NULL;
        }
        geerbt = t != NULL ? t : geerbt;
    }
    if (geerbt != NULL)
    {
        return geerbt;
    }

    // Im Teilprogramm eines abhängigen `#wenn` fehlt das `impl`; der gebundene Typ stammt aus dem Hauptprogramm
    return semantik->haupt != NULL ? sem_assoz_typ_suchen(semantik->haupt, typ, vertrag, name) : NULL;
}

static void
sem_impl_eintrag_vorbereiten(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_impl_eintrag_t* impl,
    SEM_zone_t* extra_zone)
{
    if (impl == NULL || impl->ist_vorbereitet || impl->deklaration == NULL)
    {
        return;
    }
    impl->ist_vorbereitet = true;

    SYN_knoten_t* dekl = impl->deklaration;
    SEM_zone_t* basis_zone = extra_zone != NULL
        ? extra_zone
        : (impl->modul_zone != NULL ? impl->modul_zone : semantik->global);

    SEM_zone_t* vorher_zone = semantik->zone;
    semantik->zone = basis_zone;

    if (impl->ziel_typ == NULL)
    {
        impl->ziel_typ = sem_spezifizierung_analysieren(speicher, semantik, dekl->deklaration->impl.ziel_spez);
    }
    if (impl->vertrag_typ == NULL && Spezifizierung_Gültig(dekl->deklaration->impl.vertrag_spez))
    {
        impl->vertrag_typ = sem_spezifizierung_analysieren(speicher, semantik, dekl->deklaration->impl.vertrag_spez);
        if (!Datentyp_Gültig(impl->vertrag_typ) || impl->vertrag_typ->art != SPF_DATENTYP_ART_VERTRAG)
        {
            spf_diagnostik_melden_fehler_vertrag(
                speicher, semantik->diagnostik, dekl->deklaration->impl.vertrag_spez->spanne,
                bis_text("impl ... für erwartet einen gültigen vertrag-Typ."));
            semantik->zone = vorher_zone;
            return;
        }
        if (impl->vertrag_typ->symbol != NULL && impl->vertrag_typ->deklaration != NULL)
        {
            sem_vertrag_analysieren(speicher, semantik, impl->vertrag_typ->symbol, impl->vertrag_typ->deklaration);
        }
    }

    if (!Datentyp_Gültig(impl->ziel_typ))
    {
        semantik->zone = vorher_zone;
        return;
    }

    if (impl->ziel_typ->symbol != NULL)
    {
        sem_datentyp_abschließen(speicher, semantik, impl->ziel_typ->symbol, impl->ziel_typ, false);
    }

    // Orphan-Rule-Pruefung fuer Vertrags-impls:
    // Wenn der Vertrag aus einem fremden Modul stammt UND der Zieltyp intrinsisch (eingebaut) oder fremd ist -> Fehler!
    // Ein eigener Typ als Typargument genügt auch (`MultiplizierbarMit[Vek] für D64`): nur dieses Modul und die des
    // Vertrags und des Zieltyps könnten dasselbe `impl` schreiben, und die kennen `Vek` nicht (sss-71y)
    if (impl->vertrag_typ != NULL && impl->modul_quelle.größe > 0)
    {
        BIS_text_t v_datei = (impl->vertrag_typ->deklaration != NULL)
            ? spf_stelle_datei(spf_stelle_ursprung(&impl->vertrag_typ->deklaration->spanne.von)) : bis_text("");
        BIS_text_t t_datei = (impl->ziel_typ->deklaration != NULL)
            ? spf_stelle_datei(spf_stelle_ursprung(&impl->ziel_typ->deklaration->spanne.von)) : bis_text("");
        w32 vertrag_lokal = (v_datei.größe == 0 || bis_text_ist_gleich(v_datei, impl->modul_quelle));
        w32 typ_lokal = (t_datei.größe > 0 && bis_text_ist_gleich(t_datei, impl->modul_quelle));
        w32 argument_lokal = false;
        for (g32 i = 0; i < bis_feld_anzahl(impl->vertrag_typ->generik_typ_args) && !argument_lokal; ++i)
        {
            SEM_datentyp_t* arg = *(SEM_datentyp_t**)bis_feld_zgr_element(impl->vertrag_typ->generik_typ_args, i);
            argument_lokal = arg != NULL && arg->deklaration != NULL &&
                bis_text_ist_gleich(spf_stelle_datei(spf_stelle_ursprung(&arg->deklaration->spanne.von)), impl->modul_quelle);
        }
        if (!vertrag_lokal && !typ_lokal && !argument_lokal)
        {
            spf_diagnostik_melden_fehler_vertrag(
                speicher, semantik->diagnostik, dekl->spanne,
                bis_text("Orphan-Regel verletzt: Weder Vertrag noch Zieltyp noch ein Typargument des Vertrags "
                         "gehören zum aktuellen Modul."));
        }
    }

    // Impl-Zone mit `Ego -> ziel_typ`
    SEM_zone_t* impl_zone = spf_sem_zone(speicher, bis_text("impl"), basis_zone);
    // Im Rumpf einer Closure bleibt `Ego` der Typ der umgebenden Methode
    SEM_symbol_t ego_sym = sem_symbol_datentyp(
        speicher, dekl->spanne, SYM_DATENTYP, SYM_BEHANDELT,
        impl->ist_closure ? impl->ziel_typ->symbol->name : bis_text(SCHLÜSSELWORT_EGO_TYP), impl->ziel_typ);
    sem_registrieren_symbol(speicher, semantik, impl_zone, ego_sym.name, &ego_sym);

    SEM_datentyp_t* vorher_ego = semantik->aktuelles_ego_typ;
    SEM_impl_eintrag_t* vorher_impl = semantik->aktuelles_impl;
    semantik->aktuelles_ego_typ = impl->ziel_typ;
    semantik->aktuelles_impl = impl;
    semantik->zone = impl_zone;

    // 1. Assoziierte Typen aufloesen
    BIS_feld_t at_list = dekl->deklaration->impl.assoziierte_typen;
    for (g32 i = 0; i < bis_feld_anzahl(at_list); ++i)
    {
        SYN_knoten_t* at_dekl = bis_feld_zgr_element(at_list, i);
        SYN_knoten_t* nk = bis_feld_zgr_element(at_dekl->deklaration->namen, 0);
        BIS_text_t aname = SynAusdr_Text(nk).wert;
        SEM_datentyp_t* adt = sem_spezifizierung_analysieren(speicher, semantik, at_dekl->deklaration->typ_alias.ziel);
        SEM_impl_assoz_typ_t eintrag = { .name = aname, .datentyp = adt, .spanne = nk->spanne };
        sem_verweis_auf(semantik, aname, nk->spanne, nk->spanne, SPF_NAME_TYP, adt);
        bis_sf_hinzufügen(speicher, &impl->assoziierte_typen, eintrag);
    }

    // 2. Assoziierte Konstanten aufloesen
    BIS_feld_t ak_list = dekl->deklaration->impl.assoziierte_konstanten;
    for (g32 i = 0; i < bis_feld_anzahl(ak_list); ++i)
    {
        SYN_knoten_t* ak_dekl = bis_feld_zgr_element(ak_list, i);
        SYN_knoten_t* nk = bis_feld_zgr_element(ak_dekl->deklaration->namen, 0);
        BIS_text_t kname = SynAusdr_Text(nk).wert;
        SEM_datentyp_t* kdt = sem_spezifizierung_analysieren(speicher, semantik, ak_dekl->deklaration->spezifizierung);
        if (Datentyp_Gültig(kdt) && kdt->symbol != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, kdt->symbol, kdt, false);
        }
        g64 kwert = 0;
        w32 hat_w = false;
        SYN_knoten_t* kausdr = NULL;
        if (Ausdruck_Gültig(ak_dekl->deklaration->initialisierung))
        {
            kausdr = ak_dekl->deklaration->initialisierung;
            sem_ausdruck_analysieren(speicher, semantik, kausdr, kdt);
            if (Datentyp_Gültig(kdt) && Datentyp_Gültig(kausdr->datentyp) &&
                !sem_wert_passt(speicher, semantik, kdt, kausdr))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, kausdr->spanne, kdt, kausdr->datentyp);
            }
            else if (!sem_ist_erstellungszeit_wert(semantik, kausdr))
            {
                spf_diagnostik_melden_fehler_generik(
                    speicher, semantik->diagnostik, kausdr->spanne,
                    bis_text("Eine assoziierte Konstante muss zur Erstellungszeit feststehen."));
            }
            if (Datentyp_Gültig(kdt) && kdt->art == SPF_DATENTYP_ART_GANZE_ZAHL && kdt->größe <= 8)
            {
                hat_w = sem_konstante_ganzzahl_auswerten(kausdr, &kwert);
            }
        }
        else
        {
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, ak_dekl->spanne,
                bis_text("Eine assoziierte Konstante in 'impl' benötigt einen Wert."));
        }
        SEM_impl_assoz_konst_t ke = {
            .spanne = nk->spanne, .name = kname, .datentyp = kdt, .wert = kwert, .hat_wert = hat_w, .ausdruck = kausdr };
        sem_verweis_auf(semantik, kname, nk->spanne, nk->spanne, SPF_NAME_KONSTANTE, kdt);
        bis_sf_hinzufügen(speicher, &impl->assoziierte_konstanten, ke);
    }

    // 3. Alle definierten Methoden vorbereiten
    BIS_feld_t m_list = dekl->deklaration->impl.methoden;
    for (g32 i = 0; i < bis_feld_anzahl(m_list); ++i)
    {
        SYN_knoten_t* m_dekl = bis_feld_zgr_element(m_list, i);
        if (m_dekl == NULL || m_dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE) continue;

        SYN_knoten_t* nk = bis_feld_zgr_element(m_dekl->deklaration->namen, 0);
        BIS_text_t mname = SynAusdr_Text(nk).wert;
        BIS_text_t ir_name = sem_methode_ir_name_bilden(speicher, impl->ziel_typ, impl->vertrag_typ, mname);

        BIS_Feld(SEM_datentyp_t*) params = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
        SEM_datentyp_t* m_dt = sem_datentyp_routine(speicher, params, NULL, m_dekl);
        m_dt->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
        m_dt->ist_abgeschlossen = false;

        SEM_symbol_t* m_sym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
        *m_sym = sem_symbol_datentyp(speicher, m_dekl->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, ir_name, m_dt);
        m_sym->zone = spf_sem_zone(speicher, ir_name, impl_zone);
        m_sym->knoten = m_dekl;

        m_dt->symbol = m_sym;
        m_dekl->symbol = m_sym;
        m_dekl->datentyp = m_dt;
        m_dekl->deklaration->symbol = m_sym;
        nk->symbol = m_sym;
        if (impl->ist_closure)
        {
            sem_closure_namen_einführen(speicher, semantik, m_sym, impl->ziel_typ);
        }
        else
        {
            sem_verweis_auf(semantik, mname, nk->spanne, nk->spanne, SPF_NAME_METHODE, m_dt);
        }
        // Der Name einer Closure-Methode steht nicht im Quelltext
        for (g32 v = 0; impl->vertrag_typ != NULL && !impl->ist_closure && v < bis_feld_anzahl(impl->vertrag_typ->vertrag.methoden); ++v)
        {
            SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(impl->vertrag_typ->vertrag.methoden, v);
            if (bis_text_ist_gleich(vm->name, mname))
            {
                sem_verweis_gruppe(semantik, mname, nk->spanne, vm->deklaration->spanne);
            }
        }

        // Signatur mit impl_zone als Elternzone vorbereiten (damit Ego & Generik-Parameter sichtbar sind!)
        if (!sem_methode_als_vorlage(impl, m_sym, impl_zone))
        {
            SEM_zone_t* ges_global = semantik->global;
            semantik->global = impl_zone;
            sem_routine_signatur_vorbereiten(speicher, semantik, m_sym, m_dekl);
            semantik->global = ges_global;
        }

        SYN_knoten_t* rausdr = m_dekl->deklaration->routine.ausdruck;
        SEM_impl_methode_t me = {
            .name = mname,
            .ir_name = ir_name,
            .deklaration = m_dekl,
            .symbol = m_sym,
            .ist_methode = (rausdr != NULL && rausdr->ausdruck->routine.ist_methode),
            .ego_ist_zeiger = (rausdr != NULL && rausdr->ausdruck->routine.ego_ist_zeiger),
            .ist_analysiert = false,
        };
        bis_sf_hinzufügen(speicher, &impl->methoden, me);
    }
    sem_impl_überladungen_eintragen(speicher, semantik, impl);

    // 4. Falls Vertrags-impl: Pflicht-Typen, Pflicht-Methoden pruefen & Default-Methoden klonen!
    if (impl->vertrag_typ != NULL)
    {
        SEM_datentyp_t* vdt = impl->vertrag_typ;
        for (g32 a = 0; a < bis_feld_anzahl(vdt->vertrag.assoziierte_typen); ++a)
        {
            SEM_datentyp_vertrag_typ_t* vt = bis_feld_zgr_element(vdt->vertrag.assoziierte_typen, a);
            w32 gef = false;
            for (n64 k = 0; k < bis_sf_anzahl(&impl->assoziierte_typen); ++k)
            {
                SEM_impl_assoz_typ_t* ia = bis_sf_element(&impl->assoziierte_typen, k);
                if (bis_text_ist_gleich(ia->name, vt->name))
                {
                    gef = true;
                    break;
                }
            }
            if (!gef)
            {
                spf_diagnostik_melden_fehler_vertrag(
                    speicher, semantik->diagnostik, dekl->spanne,
                    bis_text("Fehlender assoziierter Typ in impl Vertrag für Typ."));
            }
        }

        // Zone für Vertragssignaturen & Default-Methoden: sieht das Vertragsmodul, `Ego` und generische Vertragsparameter
        SEM_zone_t* vertrag_sig_basis = (vdt->modul_zone != NULL) ? vdt->modul_zone : impl_zone;
        SEM_zone_t* vertrag_sig_zone = spf_sem_zone(speicher, bis_text("vertrag_sig"), vertrag_sig_basis);
        SEM_symbol_t v_ego_sym = sem_symbol_datentyp(
            speicher, dekl->spanne, SYM_DATENTYP, SYM_BEHANDELT, bis_text(SCHLÜSSELWORT_EGO_TYP), impl->ziel_typ);
        sem_registrieren_symbol(speicher, semantik, vertrag_sig_zone, v_ego_sym.name, &v_ego_sym);
        sem_schranke_merken(speicher, vertrag_sig_zone, v_ego_sym.name, impl->ziel_typ, vdt);
        if (vdt->generik_vorlage != NULL && vdt->generik_vorlage->deklaration != NULL)
        {
            BIS_feld_t vgparams = vdt->generik_vorlage->deklaration->deklaration->generik_parameter;
            g32 vgp_anz = bis_feld_anzahl(vgparams);
            for (g32 k = 0; k < vgp_anz && k < bis_feld_anzahl(vdt->generik_typ_args); ++k)
            {
                SYN_generik_param_t* gp = bis_feld_zgr_element(vgparams, k);
                if (gp->ist_konst)
                {
                    SEM_datentyp_t* kdt = semantik->typen.n64;
                    SEM_symbol_t ksym = sem_symbol_datentyp(speicher, gp->spanne, SYM_KONSTANTE, SYM_BEHANDELT, gp->name, kdt);
                    ksym.hat_konst_wert = true;
                    ksym.konst_ganz_wert = *(g64*)bis_feld_zgr_element(vdt->generik_konst_args, k);
                    sem_registrieren_symbol(speicher, semantik, vertrag_sig_zone, ksym.name, &ksym);
                }
                else
                {
                    SEM_datentyp_t* adt = *(SEM_datentyp_t**)bis_feld_zgr_element(vdt->generik_typ_args, k);
                    SEM_symbol_t tsym = sem_symbol_datentyp(speicher, gp->spanne, SYM_DATENTYP, SYM_BEHANDELT, gp->name, adt);
                    sem_registrieren_symbol(speicher, semantik, vertrag_sig_zone, tsym.name, &tsym);
                }
            }
        }

        impl->vertrag_zone = vertrag_sig_zone;

        // Pflicht-Konstanten des Vertrags pruefen
        for (g32 a = 0; a < bis_feld_anzahl(vdt->vertrag.assoziierte_konstanten); ++a)
        {
            SYN_knoten_t* vk = bis_feld_zgr_element(vdt->vertrag.assoziierte_konstanten, a);
            SYN_knoten_t* vnk = bis_feld_zgr_element(vk->deklaration->namen, 0);
            BIS_text_t vname = SynAusdr_Text(vnk).wert;
            SEM_impl_assoz_konst_t* gef_k = NULL;
            for (n64 k = 0; k < bis_sf_anzahl(&impl->assoziierte_konstanten); ++k)
            {
                SEM_impl_assoz_konst_t* ik = bis_sf_element(&impl->assoziierte_konstanten, k);
                if (bis_text_ist_gleich(ik->name, vname))
                {
                    gef_k = ik;
                    break;
                }
            }
            if (gef_k == NULL)
            {
                spf_diagnostik_melden_fehler_vertrag(
                    speicher, semantik->diagnostik, dekl->spanne,
                    bis_text("Fehlende assoziierte Konstante in impl Vertrag für Typ."));
            }
            else if (Datentyp_Gültig(gef_k->datentyp))
            {
                semantik->zone = vertrag_sig_zone;
                SEM_datentyp_t* erw_dt = sem_spezifizierung_analysieren(
                    speicher, semantik, syn_knoten_klonen(speicher, vk->deklaration->spezifizierung));
                semantik->zone = impl_zone;
                if (Datentyp_Gültig(erw_dt) && !sem_datentypen_kompatibel(erw_dt, gef_k->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, gef_k->spanne, erw_dt, gef_k->datentyp);
                }
            }
        }

        for (g32 m = 0; m < bis_feld_anzahl(vdt->vertrag.methoden); ++m)
        {
            SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vdt->vertrag.methoden, m);
            SEM_impl_methode_t* gef_m = sem_impl_methode_in_eintrag_suchen(impl, vm->name);
            if (gef_m == NULL)
            {
                if (vm->hat_standard_rumpf || impl->geerbt_feld.größe > 0)
                {
                    // Default-Methode aus dem Vertrag fuer diesen Typ klonen & vorbereiten!
                    SYN_knoten_t* klon = syn_knoten_klonen(speicher, vm->deklaration);
                    if (impl->geerbt_feld.größe > 0)
                    {
                        sem_erbe_methode_füllen(speicher, semantik, impl, vertrag_sig_zone, klon, vm);
                    }
                    BIS_text_t ir_name = sem_methode_ir_name_bilden(speicher, impl->ziel_typ, impl->vertrag_typ, vm->name);

                    BIS_Feld(SEM_datentyp_t*) params = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
                    SEM_datentyp_t* m_dt = sem_datentyp_routine(speicher, params, NULL, klon);
                    m_dt->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
                    m_dt->ist_abgeschlossen = false;

                    SEM_symbol_t* m_sym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
                    *m_sym = sem_symbol_datentyp(speicher, klon->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, ir_name, m_dt);
                    m_sym->zone = spf_sem_zone(speicher, ir_name, vertrag_sig_zone);
                    m_sym->knoten = klon;
                    m_dt->symbol = m_sym;
                    klon->symbol = m_sym;
                    klon->datentyp = m_dt;
                    klon->deklaration->symbol = m_sym;
                    SYN_knoten_t* nk = bis_feld_zgr_element(klon->deklaration->namen, 0);
                    if (nk != NULL) nk->symbol = m_sym;

                    if (!sem_methode_als_vorlage(impl, m_sym, vertrag_sig_zone))
                    {
                        SEM_zone_t* ges_global = semantik->global;
                        semantik->global = vertrag_sig_zone;
                        sem_routine_signatur_vorbereiten(speicher, semantik, m_sym, klon);
                        semantik->global = ges_global;
                    }

                    SEM_impl_methode_t me = {
                        .name = vm->name,
                        .ir_name = ir_name,
                        .deklaration = klon,
                        .symbol = m_sym,
                        .ist_methode = vm->ist_methode,
                        .ego_ist_zeiger = vm->ego_ist_zeiger,
                        .ist_vorgabe = true,
                        .ist_analysiert = false,
                    };
                    bis_sf_hinzufügen(speicher, &impl->methoden, me);
                }
                else
                {
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, dekl->spanne,
                        bis_text("Pflicht-Methode des Vertrags fehlt in impl."));
                }
            }
            else if (sem_ist_generische_routine(vm->deklaration) || sem_ist_generische_routine(gef_m->deklaration))
            {
                sem_methode_generisch_vergleichen(speicher, semantik, vm, gef_m, vertrag_sig_zone, impl_zone);
            }
            else
            {
                // Signatur-Kompatibilitaet gegen Vertragssignatur (mit Ego = ziel_typ) pruefen
                SYN_knoten_t* v_sig_klon = syn_knoten_klonen(speicher, vm->deklaration);
                BIS_Feld(SEM_datentyp_t*) vp = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
                SEM_datentyp_t* erw_dt = sem_datentyp_routine(speicher, vp, NULL, v_sig_klon);
                erw_dt->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
                SEM_symbol_t vsym = sem_symbol_datentyp(speicher, v_sig_klon->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, vm->name, erw_dt);
                vsym.zone = spf_sem_zone(speicher, vm->name, vertrag_sig_zone);
                SEM_zone_t* ges_global = semantik->global;
                semantik->global = vertrag_sig_zone;
                sem_routine_signatur_vorbereiten(speicher, semantik, &vsym, v_sig_klon);
                semantik->global = ges_global;
                if (impl->ist_closure)
                {
                    sem_closure_signatur_ergänzen(gef_m->symbol, erw_dt);
                }

                // Aufrufer bündeln Argumente anhand der Syntax: '..T' muss auf beiden Seiten stehen
                SYN_knoten_t* v_rausdr = vm->deklaration->deklaration->routine.ausdruck;
                SYN_knoten_t* i_rausdr = gef_m->deklaration->deklaration->routine.ausdruck;
                g32 v_anz = bis_feld_anzahl(v_rausdr->ausdruck->routine.parameter);
                g32 i_anz = bis_feld_anzahl(i_rausdr->ausdruck->routine.parameter);
                w32 v_var = v_anz > 0 && syn_parameter_ist_variadisch(
                    bis_feld_zgr_element(v_rausdr->ausdruck->routine.parameter, v_anz - 1));
                w32 i_var = i_anz > 0 && syn_parameter_ist_variadisch(
                    bis_feld_zgr_element(i_rausdr->ausdruck->routine.parameter, i_anz - 1));

                w32 passt = v_var == i_var && sem_datentypen_kompatibel(erw_dt, gef_m->symbol->datentyp, false);
                if (!passt && impl->ist_closure)
                {
                    sem_closure_signatur_melden(speicher, semantik, impl, erw_dt, gef_m->symbol->datentyp);
                }
                else if (!passt)
                {
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, gef_m->deklaration->spanne,
                        bis_text("Methodensignatur stimmt nicht mit der Vertragssignatur überein."));
                }
            }
        }
    }

    semantik->aktuelles_ego_typ = vorher_ego;
    semantik->aktuelles_impl = vorher_impl;
    semantik->zone = vorher_zone;
}

static void
sem_impl_eintrag_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_impl_eintrag_t* impl,
    SEM_zone_t* extra_zone)
{
    if (impl == NULL || impl->ist_analysiert || impl->ist_generisch_vorlage || impl->ziel_typ == NULL)
    {
        return;
    }

    // Eine vorgemerkte Ausprägung sieht ihre Typargumente, auch wenn sie erst am Ende drankommt
    if (extra_zone == NULL)
    {
        extra_zone = impl->bindungs_zone;
    }
    if (semantik->impl_rumpf_tiefe >= SEM_MAX_IMPL_RÜMPFE && semantik->in_definitionsprüfung == 0)
    {
        impl->bindungs_zone = extra_zone;
        if (!impl->rumpf_ausstehend)
        {
            impl->rumpf_ausstehend = true;
            semantik->impl_ausstehend += 1;
        }
        return;
    }
    impl->ist_analysiert = true;
    SPF_verzeichnis_t* vorher_verzeichnis = semantik->verzeichnis;
    if (impl->geerbt_feld.größe > 0)
    {
        semantik->verzeichnis = NULL; // steht nicht im Quelltext
    }
    SEM_zone_t* basis_zone = extra_zone != NULL
        ? extra_zone
        : (impl->modul_zone != NULL ? impl->modul_zone : semantik->global);
    SEM_zone_t* impl_zone = spf_sem_zone(speicher, bis_text("impl_rumpf"), basis_zone);
    SEM_symbol_t ego_sym = sem_symbol_datentyp(
        speicher, impl->deklaration->spanne, SYM_DATENTYP, SYM_BEHANDELT, bis_text(SCHLÜSSELWORT_EGO_TYP), impl->ziel_typ);
    sem_registrieren_symbol(speicher, semantik, impl_zone, ego_sym.name, &ego_sym);

    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_datentyp_t* vorher_ego = semantik->aktuelles_ego_typ;
    SEM_impl_eintrag_t* vorher_impl = semantik->aktuelles_impl;

    semantik->aktuelles_ego_typ = impl->ziel_typ;
    semantik->aktuelles_impl = impl;
    semantik->zone = impl_zone;
    // Der Rumpf entsteht oft mitten in einem anderen; dessen Ausdruckstiefe zählt nicht mit, sonst
    // schneidet `SEM_MAX_TIEFE` ihn stumm ab
    g32 vorher_tiefe = semantik->rekursion_tiefe;
    semantik->rekursion_tiefe = 0;
    semantik->tiefe_darunter += vorher_tiefe;
    semantik->impl_rumpf_tiefe += 1;
    // Der Rumpf einer Closure gehört zur umgebenden Routine
    SEM_symbol_t* vorher_vorlage = semantik->aktuelle_vorlage;
    w32 vorher_beschriftet = semantik->beschriftet_aufrufe;
    if (!impl->ist_closure)
    {
        semantik->aktuelle_vorlage = NULL;
        semantik->beschriftet_aufrufe = false;
    }

    n64 anz = bis_sf_anzahl(&impl->methoden);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_methode_t* m = bis_sf_element(&impl->methoden, i);
        if (m->ist_analysiert) continue;
        m->ist_analysiert = true;
        const SYN_knoten_t* routine = m->deklaration->deklaration->routine.ausdruck;
        if (routine != NULL && routine->ausdruck != NULL && routine->ausdruck->routine.ohne_rumpf.größe > 0)
        {
            m->symbol->status = SYM_BEHANDELT;
            continue;
        }
        // Der Rumpf einer Closure sieht die umgebende Routine, eine Vorgabe des Vertrags nur dessen Modul
        semantik->zone = impl->ist_closure || m->ist_vorgabe ? m->symbol->zone->über : impl_zone;
        if (m->symbol->datentyp->ist_generisch_vorlage)
        {
            sem_methode_definition_prüfen(speicher, semantik, impl, m);
            m->symbol->status = SYM_BEHANDELT;
            continue;
        }
        sem_routine_analysieren(speicher, semantik, m->symbol, m->deklaration);
        m->symbol->status = SYM_BEHANDELT;
    }

    semantik->aktuelles_ego_typ = vorher_ego;
    semantik->aktuelles_impl = vorher_impl;
    semantik->zone = vorher_zone;
    semantik->rekursion_tiefe = vorher_tiefe;
    semantik->tiefe_darunter -= vorher_tiefe;
    semantik->impl_rumpf_tiefe -= 1;
    semantik->aktuelle_vorlage = vorher_vorlage;
    semantik->beschriftet_aufrufe = vorher_beschriftet;
    semantik->verzeichnis = vorher_verzeichnis;

    if (semantik->impl_rumpf_tiefe == 0 && !semantik->impl_nachholen && semantik->impl_vorbereitungen == 0 &&
        semantik->impl_ausstehend > 0)
    {
        sem_impl_ausstehende_analysieren(speicher, semantik);
    }
}

// Nennt die Schranke eine generische `schablone` bzw. `variante` ohne Typargumente? Dann deren Vorlage, sonst NULL.
static SEM_datentyp_t*
sem_generik_schranke_vorlage(SEM_t* semantik, SYN_knoten_t* schranke)
{
    if (schranke == NULL || schranke->spezifizierung == NULL)
    {
        return NULL;
    }
    if (schranke->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        if (bis_feld_anzahl(schranke->spezifizierung->bezeichner.typ_argumente) > 0)
        {
            return NULL;
        }
    }
    else if (schranke->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
    {
        if (bis_feld_anzahl(schranke->spezifizierung->assoziiert.typ_argumente) > 0)
        {
            return NULL;
        }
    }
    else
    {
        return NULL;
    }
    SEM_symbol_t* symbol = sem_spezifizierung_symbol_suchen(semantik, semantik->zone, schranke);
    if (symbol == NULL || symbol->art != SYM_DATENTYP || symbol->datentyp == NULL ||
        !symbol->datentyp->ist_generisch_vorlage || symbol->datentyp->art == SPF_DATENTYP_ART_VERTRAG)
    {
        return NULL;
    }
    return symbol->datentyp;
}

// Typ aus dem Kopf einer noch nicht erfassten `impl`. Ein bloßer Name wird nur nachgeschlagen: ihn zu
// analysieren stieße die Felder seiner Schablone an, die genau diese `impl` brauchen können, und
// meldete Unbekanntes ein zweites Mal
static SEM_datentyp_t*
sem_impl_kopf_typ(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* basis_zone, SYN_knoten_t* spez)
{
    SEM_zone_t* zone = basis_zone != NULL ? basis_zone : semantik->global;
    w32 ohne_targs = (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
                      bis_feld_anzahl(spez->spezifizierung->bezeichner.typ_argumente) == 0) ||
                     (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT &&
                      !Spezifizierung_Gültig(spez->spezifizierung->assoziiert.vertrag_spez) &&
                      bis_feld_anzahl(spez->spezifizierung->assoziiert.typ_argumente) == 0);
    if (ohne_targs)
    {
        SEM_symbol_t* symbol = sem_spezifizierung_symbol_suchen(semantik, zone, spez);
        if (symbol == NULL)
        {
            return NULL;
        }
        if (symbol->art == SYM_DATENTYP && symbol->datentyp != NULL &&
            (symbol->knoten == NULL || symbol->knoten->art != AST_KNOTEN_DEKLARATION_TYP_ALIAS))
        {
            return symbol->datentyp;
        }
    }
    SEM_zone_t* vorher = semantik->zone;
    semantik->zone = zone;
    SEM_datentyp_t* typ = sem_spezifizierung_analysieren(speicher, semantik, syn_knoten_klonen(speicher, spez));
    semantik->zone = vorher;
    return typ;
}

// Wie sem_typ_implementiert_vertrag, findet aber auch noch nicht vorbereitete `impl`: eine Signatur
// kann einen Typ ausprägen, bevor dessen `impl` erfasst ist, und die Antwort darf davon nicht abhängen.
// Gilt für Vertragsschranken und `#wenn T | Vertrag`.
static w32
sem_schranke_erfüllt(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (sem_typ_implementiert_vertrag(semantik, typ, vertrag))
    {
        return true;
    }
    w32 erg = false;
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls) && !erg; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        // `wird_gesucht`: `impl V für Box[Z]` prägt beim Vergleich Box[Z] aus, was wieder hierher führt
        // Vollständig erfasste hat die Suche oben gesehen; eine gerade entstehende zählt hier noch
        if (imp->ist_generisch_vorlage || (imp->ziel_typ != NULL && imp->vertrag_typ != NULL) || imp->wird_gesucht)
        {
            continue;
        }
        SYN_knoten_t* vspez = imp->deklaration->deklaration->impl.vertrag_spez;
        SYN_knoten_t* zspez = imp->deklaration->deklaration->impl.ziel_spez;
        if (!Spezifizierung_Gültig(vspez) || !Spezifizierung_Gültig(zspez))
        {
            continue;
        }
        imp->wird_gesucht = true;
        SEM_datentyp_t* v = sem_impl_kopf_typ(speicher, semantik, imp->modul_zone, vspez);
        // Das Ziel erst auswerten, wenn der Vertrag passt
        if (Datentyp_Gültig(v) && v->art == SPF_DATENTYP_ART_VERTRAG && sem_vertrag_hat_super(v, vertrag))
        {
            SEM_datentyp_t* z = sem_impl_kopf_typ(speicher, semantik, imp->modul_zone, zspez);
            erg = Datentyp_Gültig(z) && sem_datentyp_ist_gleich_nominal(z, typ);
        }
        imp->wird_gesucht = false;
    }
    return erg || (!semantik->impls_erfasst && sem_erbe_absehbar(speicher, semantik, typ, vertrag)) ||
        sem_schranke_im_hauptprogramm(semantik, typ, vertrag);
}

static void
sem_schranke_merken(
    BIS_speicher_t* speicher, SEM_zone_t* zone, BIS_text_t name, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    SEM_schranke_t neu = { .name = name, .typ = typ, .vertrag = vertrag };
    bis_feld_zgr_hinzufügen(speicher, &zone->schranken, &neu);
}

// Prüft die Schranken und merkt sie in `bindungs_zone` für Aufrufe im Rumpf (semantik_schranke.c)
static w32
sem_generik_schranken_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_Feld(SYN_generik_param_t*) gparams,
    BIS_Feld(SYN_wobei_schranke_t*) wobei,
    SEM_datentyp_t** typ_args,
    w32* ist_konst_mask,
    g32 arg_anz,
    SEM_zone_t* bindungs_zone,
    SPF_spanne_t spanne,
    w32 still)
{
    SEM_zone_t* vorher = semantik->zone;
    semantik->zone = bindungs_zone;
    w32 ok = true;

    // 1. Inline-Schranken: `T | Gleich ∧ Ordnung`
    g32 gp_anz = bis_feld_anzahl(gparams);
    for (g32 i = 0; i < gp_anz && i < arg_anz; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if (gp->ist_konst || (ist_konst_mask != NULL && ist_konst_mask[i])) continue;
        SEM_datentyp_t* arg_dt = typ_args[i];
        if (!Datentyp_Gültig(arg_dt)) continue;

        for (g32 s = 0; s < bis_feld_anzahl(gp->schranken); ++s)
        {
            SYN_knoten_t* sc_spez = bis_feld_zgr_element(gp->schranken, s);
            SEM_datentyp_t* vorlage = sem_generik_schranke_vorlage(semantik, sc_spez);
            if (vorlage != NULL)
            {
                // `?T | Box`: T muss eine Ausprägung von Box sein
                if (arg_dt->art != SPF_DATENTYP_ART_GENERIK_PARAM && arg_dt->generik_vorlage != vorlage)
                {
                    if (!still)
                    {
                        spf_diagnostik_melden_fehler_generik(
                            speicher, semantik->diagnostik, spanne,
                            bis_text("Typargument ist keine Ausprägung der als Schranke genannten Vorlage."));
                    }
                    ok = false;
                }
                continue;
            }
            SEM_datentyp_t* v_dt = sem_spezifizierung_analysieren(speicher, semantik, sc_spez);
            if (Datentyp_Gültig(v_dt) && v_dt->art == SPF_DATENTYP_ART_VERTRAG)
            {
                sem_schranke_merken(speicher, bindungs_zone, gp->name, arg_dt, v_dt);
                if (!sem_schranke_erfüllt(speicher, semantik, arg_dt, v_dt))
                {
                    if (!still)
                    {
                        sem_schranke_melden(
                            speicher, semantik, semantik->diagnostik, spanne, arg_dt, v_dt,
                            bis_text("Typargument erfüllt die erforderliche Vertragsschranke nicht."));
                    }
                    ok = false;
                }
            }
        }
    }

    // 2. wobei-Schranken: `wobei T | Anzeige`
    for (g32 w = 0; w < bis_feld_anzahl(wobei); ++w)
    {
        SYN_wobei_schranke_t* ws = bis_feld_zgr_element(wobei, w);
        SEM_datentyp_t* ziel_dt = sem_spezifizierung_analysieren(speicher, semantik, ws->ziel_spez);
        if (!Datentyp_Gültig(ziel_dt)) continue;
        for (g32 s = 0; s < bis_feld_anzahl(ws->schranken); ++s)
        {
            SYN_knoten_t* sc_spez = bis_feld_zgr_element(ws->schranken, s);
            SEM_datentyp_t* v_dt = sem_spezifizierung_analysieren(speicher, semantik, sc_spez);
            if (Datentyp_Gültig(v_dt) && v_dt->art == SPF_DATENTYP_ART_VERTRAG)
            {
                if (ws->ziel_spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
                {
                    sem_schranke_merken(
                        speicher, bindungs_zone, ws->ziel_spez->spezifizierung->bezeichner.name, ziel_dt, v_dt);
                }
                if (!sem_schranke_erfüllt(speicher, semantik, ziel_dt, v_dt))
                {
                    if (!still)
                    {
                        sem_schranke_melden(
                            speicher, semantik, semantik->diagnostik, spanne, ziel_dt, v_dt,
                            bis_text("wobei-Schranke ist für das konkrete Typargument nicht erfüllt."));
                    }
                    ok = false;
                }
            }
        }
    }

    semantik->zone = vorher;
    return ok;
}

static SEM_zone_t*
sem_generik_bindungs_zone_erstellen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_Feld(SYN_generik_param_t*) gparams,
    SEM_datentyp_t** typ_args,
    g64* konst_args,
    w32* ist_konst_mask,
    g32 arg_anz)
{
    SEM_zone_t* z = spf_sem_zone(speicher, bis_text("generik_instanz"), semantik->global);
    g32 gp_anz = bis_feld_anzahl(gparams);
    for (g32 i = 0; i < gp_anz && i < arg_anz; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if (gp->ist_konst || (ist_konst_mask != NULL && ist_konst_mask[i]))
        {
            SEM_datentyp_t* kdt = gp->konst_typ != NULL
                ? sem_spezifizierung_analysieren(speicher, semantik, gp->konst_typ)
                : semantik->typen.n64;
            SEM_symbol_t sym = sem_symbol_datentyp(speicher, gp->spanne, SYM_KONSTANTE, SYM_BEHANDELT, gp->name, kdt);
            sym.hat_konst_wert = true;
            sym.konst_ganz_wert = konst_args != NULL ? konst_args[i] : 0;
            sem_registrieren_symbol(speicher, semantik, z, sym.name, &sym);
            sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne, SPF_NAME_PARAMETER, kdt);
        }
        else
        {
            SEM_symbol_t sym = sem_symbol_datentyp(speicher, gp->spanne, SYM_DATENTYP, SYM_BEHANDELT, gp->name, typ_args[i]);
            sem_registrieren_symbol(speicher, semantik, z, sym.name, &sym);
            sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne, SPF_NAME_TYPPARAMETER, NULL);
        }
    }
    return z;
}

// `Paar[T]` aus `impl[T] MultiplizierbarMit[Paar[T]] für D64`. NULL, wenn das `impl` einen anderen Vertrag betrifft
// oder schon über seinen generischen Zieltyp ausgeprägt wird
static SYN_knoten_t*
sem_impl_typargument_spez(SEM_t* semantik, SYN_knoten_t* dekl, SEM_zone_t* zone, const char* vertrag_name)
{
    SYN_knoten_t* vspez = dekl->deklaration->impl.vertrag_spez;
    SYN_knoten_t* zspez = dekl->deklaration->impl.ziel_spez;
    if (!Spezifizierung_Gültig(vspez) || !Spezifizierung_Gültig(zspez))
    {
        return NULL;
    }
    BIS_feld_t argumente = {0};
    if (vspez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        argumente = vspez->spezifizierung->bezeichner.typ_argumente;
    }
    else if (vspez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
    {
        argumente = vspez->spezifizierung->assoziiert.typ_argumente;
    }
    if (bis_feld_anzahl(argumente) < 1)
    {
        return NULL;
    }
    SEM_symbol_t* vertrag = sem_spezifizierung_symbol_suchen(semantik, zone, vspez);
    if (vertrag == NULL || !bis_text_ist_gleich(vertrag->name, bis_text((char*)vertrag_name)))
    {
        return NULL;
    }
    w32 ziel_benannt = zspez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER ||
        zspez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT;
    SEM_symbol_t* ziel = ziel_benannt ? sem_spezifizierung_symbol_suchen(semantik, zone, zspez) : NULL;
    if (ziel != NULL && ziel->datentyp != NULL && ziel->datentyp->ist_generisch_vorlage)
    {
        return NULL;
    }
    return bis_feld_zgr_element(argumente, 0);
}

// Prägt die generischen `impl` für `ziel_typ` aus. Mit `argument_von` stattdessen die des Vertrags dieses Namens, die
// `ziel_typ` als erstes Typargument nennen und nicht selbst für einen generischen Typ gelten:
// `impl[T] MultiplizierbarMit[Paar[T]] für D64` (sss-71y)
static void
sem_impl_instanziieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_datentyp_t* ziel_typ,
    const char* argument_von)
{
    if (semantik == NULL || ziel_typ == NULL || ziel_typ->generik_vorlage == NULL)
    {
        return;
    }

    BIS_text_t vorlage_name = (ziel_typ->generik_vorlage->symbol != NULL)
        ? ziel_typ->generik_vorlage->symbol->name
        : bis_text("");
    if (vorlage_name.größe == 0) return;

    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* vorlage_imp = bis_sf_element(&semantik->impls, i);
        if (!vorlage_imp->ist_generisch_vorlage || vorlage_imp->deklaration == NULL) continue;

        SEM_zone_t* imp_zone = vorlage_imp->modul_zone != NULL ? vorlage_imp->modul_zone : semantik->global;
        SYN_knoten_t* zspez = vorlage_imp->deklaration->deklaration->impl.ziel_spez;
        if (argument_von != NULL)
        {
            zspez = sem_impl_typargument_spez(semantik, vorlage_imp->deklaration, imp_zone, argument_von);
        }
        if (zspez == NULL ||
            (zspez->art != AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
             zspez->art != AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT))
        {
            continue;
        }
        SEM_symbol_t* z_sym = sem_spezifizierung_symbol_suchen(semantik, imp_zone, zspez);
        if (z_sym != NULL && z_sym->art == SYM_DATENTYP && z_sym->datentyp != NULL)
        {
            if (z_sym->datentyp != ziel_typ->generik_vorlage) continue;
        }
        else if (zspez->art != AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER ||
                 !bis_text_ist_gleich(zspez->spezifizierung->bezeichner.name, vorlage_name))
        {
            continue;
        }

        // Cache-Schluessel: "<impl_idx>:<monomorph_name>"
        char kbuf[512];
        int kn = snprintf(kbuf, sizeof(kbuf), "%llu:%.*s",
            (unsigned long long)i, (int)ziel_typ->monomorph_name.größe, ziel_typ->monomorph_name.daten);
        BIS_text_t cache_key = sem_text_kopieren(speicher, kbuf, kn > 0 ? (g64)kn : 0);
        if (bis_tabelle_suchen(semantik->monomorph_impl_cache, cache_key) != NULL)
        {
            continue;
        }

        // Ein importiertes Modul (oder der Importeur eines übergebenen Typs) hat sie vielleicht schon angelegt
        SEM_impl_eintrag_t* vorhanden = NULL;
        for (n64 k = 0; k < bis_sf_anzahl(&semantik->impls) && vorhanden == NULL; ++k)
        {
            SEM_impl_eintrag_t* da = bis_sf_element(&semantik->impls, k);
            if (da->vorlage != vorlage_imp->deklaration || da->verworfen)
            {
                continue;
            }
            SEM_datentyp_t* da_typ = da->ziel_typ;
            if (argument_von != NULL)
            {
                da_typ = da->vertrag_typ != NULL && bis_feld_anzahl(da->vertrag_typ->generik_typ_args) > 0
                    ? *(SEM_datentyp_t**)bis_feld_zgr_element(da->vertrag_typ->generik_typ_args, 0) : NULL;
            }
            vorhanden = da_typ == ziel_typ ? da : NULL;
        }
        if (vorhanden != NULL)
        {
            bis_tabelle_setzen(speicher, semantik->monomorph_impl_cache, cache_key, vorhanden);
            continue;
        }

        // `#wenn` zwischen den Mitgliedern braucht feste Parameter
        w32 offene_argumente = false;
        for (g32 k = 0; k < bis_feld_anzahl(ziel_typ->generik_typ_args); ++k)
        {
            SEM_datentyp_t* arg = *(SEM_datentyp_t**)bis_feld_zgr_element(ziel_typ->generik_typ_args, k);
            offene_argumente = offene_argumente || sem_enthält_generik_param(arg, 0);
        }
        SYN_knoten_t* vorlage_dekl = vorlage_imp->deklaration;
        w32 bedingte_mitglieder = vorlage_dekl->deklaration->impl.hat_mitglieder
            && sem_hat_abhängiges_wenn(vorlage_dekl->deklaration->impl.mitglieder);
        if (bedingte_mitglieder && (offene_argumente || semantik->in_definitionsprüfung > 0))
        {
            semantik->unentschieden = true;
            continue;
        }

        BIS_feld_t gparams = vorlage_imp->deklaration->deklaration->generik_parameter;
        g32 gp_anz = bis_feld_anzahl(gparams);
        g32 t_anz = bis_feld_anzahl(ziel_typ->generik_typ_args);
        if (gp_anz != t_anz) continue;

        SEM_datentyp_t** typ_args = speicher->Anfordern(speicher, (g64)(gp_anz > 0 ? gp_anz : 1) * (g64)sizeof(SEM_datentyp_t*));
        g64* konst_args = speicher->Anfordern(speicher, (g64)(gp_anz > 0 ? gp_anz : 1) * (g64)sizeof(g64));
        w32* ist_konst = speicher->Anfordern(speicher, (g64)(gp_anz > 0 ? gp_anz : 1) * (g64)sizeof(w32));
        for (g32 k = 0; k < gp_anz; ++k)
        {
            SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, k);
            ist_konst[k] = gp->ist_konst;
            typ_args[k] = *(SEM_datentyp_t**)bis_feld_zgr_element(ziel_typ->generik_typ_args, k);
            konst_args[k] = *(g64*)bis_feld_zgr_element(ziel_typ->generik_konst_args, k);
        }

        SEM_zone_t* aufrufer_global = semantik->global;
        semantik->global = imp_zone;
        SEM_zone_t* bzone = sem_generik_bindungs_zone_erstellen(
            speicher, semantik, gparams, typ_args, konst_args, ist_konst, gp_anz);
        semantik->global = aufrufer_global;

        // Bedingte wobei-Schranken still pruefen (wenn nicht erfuellt, gilt dieses bedingte impl fuer diesen Typ nicht)
        w32 schranken_ok = sem_generik_schranken_prüfen(
            speicher, semantik, gparams, vorlage_imp->deklaration->deklaration->wobei_schranken,
            typ_args, ist_konst, gp_anz, bzone, vorlage_imp->deklaration->spanne, true);
        if (!schranken_ok)
        {
            continue;
        }

        // Methoden klonen & konkreten impl-Eintrag anlegen
        SYN_knoten_t* orig = vorlage_imp->deklaration;
        BIS_Feld(SYN_knoten_t*) kmeth = sem_feld_klonen(speicher, orig->deklaration->impl.methoden);
        BIS_Feld(SYN_knoten_t*) kat   = sem_feld_klonen(speicher, orig->deklaration->impl.assoziierte_typen);
        BIS_Feld(SYN_knoten_t*) kak   = sem_feld_klonen(speicher, orig->deklaration->impl.assoziierte_konstanten);
        SYN_knoten_t* k_impl_dekl = syn_deklaration_impl(
            speicher, orig->spanne,
            syn_knoten_klonen(speicher, orig->deklaration->impl.vertrag_spez),
            syn_knoten_klonen(speicher, orig->deklaration->impl.ziel_spez),
            kmeth, kat, kak);
        if (orig->deklaration->impl.hat_mitglieder)
        {
            BIS_Feld(SYN_knoten_t*) mitglieder = sem_feld_klonen(speicher, orig->deklaration->impl.mitglieder);
            SEM_zone_t* vor_bedingt = semantik->zone;
            semantik->zone = bzone;
            sem_bedingt_flachlegen(speicher, semantik, &mitglieder);
            semantik->zone = vor_bedingt;
            spf_syn_impl_verteilen(speicher, mitglieder, k_impl_dekl);
        }

        SEM_impl_eintrag_t* neu = bis_sf_anfügen(speicher, &semantik->impls);
        memset(neu, 0, sizeof(SEM_impl_eintrag_t));
        neu->deklaration = k_impl_dekl;
        neu->vorlage = orig;
        neu->ziel_typ = argument_von == NULL ? ziel_typ : NULL; // sonst aus dem Kopf des `impl`
        neu->ist_generisch_vorlage = false;
        neu->verworfen = sem_enthält_vorläufige_closure(ziel_typ, 0);
        neu->modul_quelle = vorlage_imp->modul_quelle;
        neu->modul_zone = vorlage_imp->modul_zone;
        bis_sf_init(&neu->methoden);
        bis_sf_init(&neu->assoziierte_typen);
        bis_sf_init(&neu->assoziierte_konstanten);

        bis_tabelle_setzen(speicher, semantik->monomorph_impl_cache, cache_key, neu);

        w32 vorher_unentschieden = semantik->unentschieden;
        semantik->unentschieden = false;
        g32 meldungen_vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);
        semantik->impl_vorbereitungen += 1;
        sem_impl_eintrag_vorbereiten(speicher, semantik, neu, bzone);
        semantik->impl_vorbereitungen -= 1;
        // Nennt eine Signatur ihre eigene Ausprägung (`-> Kiste[T]`), läuft dies mitten im Vorbereiten
        // eines `impl`, dem noch Methoden fehlen: die Rümpfe warten, bis es vollständig ist
        if (semantik->impl_vorbereitungen > 0 && semantik->in_definitionsprüfung == 0 &&
            !offene_argumente && !semantik->unentschieden)
        {
            neu->rumpf_ausstehend = true;
            neu->bindungs_zone = bzone;
            semantik->impl_ausstehend += 1;
        }
        else
        {
            sem_impl_eintrag_analysieren(speicher, semantik, neu, bzone);
        }
        if (semantik->unentschieden)
        {
            sem_meldungen_verwerfen(speicher, semantik, meldungen_vorher, orig->spanne);
            neu->verworfen = true;
            bis_tabelle_setzen(speicher, semantik->monomorph_impl_cache, cache_key, NULL);
        }
        semantik->unentschieden = vorher_unentschieden;
    }

    if (semantik->impl_vorbereitungen == 0 && semantik->impl_ausstehend > 0)
    {
        sem_impl_ausstehende_analysieren(speicher, semantik);
    }
}

// Die vorgemerkten Rümpfe prüfen; dabei dürfen weitere Ausprägungen entstehen
static void
sem_impl_für_typ_instanziieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* ziel_typ)
{
    sem_impl_instanziieren(speicher, semantik, ziel_typ, NULL);
}

static void
sem_impl_ausstehende_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    // An der Grenze holt sie die äußerste Prüfung nach
    if (semantik->impl_rumpf_tiefe >= SEM_MAX_IMPL_RÜMPFE)
    {
        return;
    }
    w32 vorher_nachholen = semantik->impl_nachholen;
    semantik->impl_nachholen = true;
    // Dabei können auch weiter vorn stehende Einträge wieder vorgemerkt werden
    while (semantik->impl_ausstehend > 0)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls) && semantik->impl_ausstehend > 0; ++i)
        {
            SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
            if (!imp->rumpf_ausstehend)
            {
                continue;
            }
            imp->rumpf_ausstehend = false;
            semantik->impl_ausstehend -= 1;
            sem_impl_eintrag_analysieren(speicher, semantik, imp, imp->bindungs_zone);
        }
    }
    semantik->impl_nachholen = vorher_nachholen;
}

// Steckt in einem Typargument ein Wert, dessen 'schablone' oder 'variante' gerade vermessen wird?
// `*W` braucht kein Layout von `W` und zählt nicht.
static w32
sem_argument_im_layout(SEM_datentyp_t* dt, g32 tiefe)
{
    if (dt == NULL || tiefe > SEM_MAX_GENERIK_SCHACHTELUNG)
    {
        return false;
    }
    if ((dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
         dt->art == SPF_DATENTYP_ART_VARIANTE) &&
        dt->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        return true;
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        return sem_argument_im_layout(dt->feld.basis, tiefe + 1);
    }
    g32 anz = dt->generik_vorlage != NULL ? bis_feld_anzahl(dt->generik_typ_args) : 0;
    for (g32 i = 0; i < anz; ++i)
    {
        if (sem_argument_im_layout(*(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i), tiefe + 1))
        {
            return true;
        }
    }
    return false;
}

// `Bündel[T; N]` und `Maske[T; N]` (k/bündel.md 2): Element und Zahl der Bahnen müssen 16 oder 32 Byte füllen
static w32
sem_bündel_argumente_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_eingebaute_schablone_e art,
    SEM_datentyp_t* basis,
    g64* anzahl,
    SPF_spanne_t spanne)
{
    if (sem_enthält_generik_param(basis, 0))
    {
        return true;
    }
    basis = sem_datentyp_voll(basis);
    w32 ganz = basis->art == SPF_DATENTYP_ART_GANZE_ZAHL && basis->größe <= 8;
    w32 passt = art == SYN_SCHABLONE_MASKE
        ? ganz && sem_datentyp_ist_vorzeichenlos(basis)
        : ganz || basis->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL;
    if (!passt)
    {
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne,
            art == SYN_SCHABLONE_MASKE
                ? bis_text("Eine Maske nennt die vorzeichenlose Zahl ihrer Bahnen: N8, N16, N32 oder N64.")
                : bis_text("Ein Bündel hält Zahlen: G8, G16, G32, G64, N8, N16, N32, N64, D32 oder D64."));
        return false;
    }
    g64 richtig = 16 / basis->größe;
    if (*anzahl == richtig || *anzahl == richtig * 2)
    {
        return true;
    }
    if (semantik->in_definitionsprüfung > 0)
    {
        *anzahl = richtig; // ein noch offenes `N` kann diesen Wert haben
        return true;
    }
    char text[256];
    BIS_text_t name = basis->symbol != NULL ? basis->symbol->name : bis_text("T");
    snprintf(text, sizeof(text),
        "»%s[%.*s; %lld]« gibt es nicht: Mit %.*s sind es %lld Bahnen (16 Byte) oder %lld (32 Byte).",
        art == SYN_SCHABLONE_MASKE ? "Maske" : "Bündel", (int)name.größe, name.daten, (long long)*anzahl,
        (int)name.größe, name.daten, (long long)richtig, (long long)richtig * 2);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text(kopie));
    return false;
}

// Die Methoden eines Bündels mit festen Argumenten hängen auch während einer Definitionsprüfung von nichts mehr ab
static void
sem_impl_für_bündel_instanziieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp)
{
    g32 vorher = semantik->in_definitionsprüfung;
    if (!sem_enthält_generik_param(datentyp->bündel.basis, 0))
    {
        semantik->in_definitionsprüfung = 0;
    }
    sem_impl_für_typ_instanziieren(speicher, semantik, datentyp);
    semantik->in_definitionsprüfung = vorher;
}

// Layout (falls noch offen) und generische impl-Blöcke einer Ausprägung
static void
sem_instanz_fertigstellen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp)
{
    if (datentyp->status != SPF_DATENTYP_STATUS_BEHANDELT)
    {
        if (datentyp->art == SPF_DATENTYP_ART_SCHABLONE || datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG)
        {
            sem_schablone_analysieren(speicher, semantik, datentyp->symbol, datentyp->symbol->knoten, false);
        }
        else if (datentyp->art == SPF_DATENTYP_ART_VERTRAG)
        {
            sem_vertrag_analysieren(speicher, semantik, datentyp->symbol, datentyp->symbol->knoten);
        }
        else
        {
            sem_variante_analysieren(speicher, semantik, datentyp->symbol, datentyp->symbol->knoten);
        }
    }
    datentyp->symbol->status = SYM_BEHANDELT;
    if (datentyp->art == SPF_DATENTYP_ART_VERTRAG)
    {
        return;
    }
    if (datentyp->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        sem_impl_für_bündel_instanziieren(speicher, semantik, datentyp);
        return;
    }
    // `variante W { F | Liste[W]. }`: die Signaturen aus `impl[T] Liste[T]` nehmen Werte von `W`
    // und warten deshalb, bis dessen Layout steht (sss-2vb)
    if (semantik->layout_tiefe > 0 && sem_argument_im_layout(datentyp, 0))
    {
        sem_layout_aufschieben(speicher, semantik, datentyp);
        return;
    }
    sem_impl_für_typ_instanziieren(speicher, semantik, datentyp);
}

// Prägt `vorlage_sym` mit schon ausgewerteten Argumenten aus. `hinter_zeiger`: braucht kein Layout,
// `unter_zeiger`: direktes Ziel eines '*'
static SEM_datentyp_t*
sem_generik_typ_ausprägen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* vorlage_sym,
    SEM_datentyp_t** typ_args,
    g64* konst_args,
    w32* ist_konst,
    w32 hinter_zeiger,
    w32 unter_zeiger,
    SPF_spanne_t spanne)
{
    SYN_knoten_t* dekl = vorlage_sym->knoten;
    BIS_feld_t gparams = dekl->deklaration->generik_parameter;
    g32 gp_anz = bis_feld_anzahl(gparams);

    // Mit offenen Parametern steht nicht fest, welche Zweige zur Vorlage gehören
    if (sem_vorlage_hat_abhängiges_wenn(dekl))
    {
        for (g32 i = 0; i < gp_anz; ++i)
        {
            if (ist_konst[i] ? semantik->in_definitionsprüfung > 0 : sem_enthält_generik_param(typ_args[i], 0))
            {
                semantik->unentschieden = true;
                return semantik->typen.ungültig;
            }
        }
    }

    SYN_eingebaute_schablone_e bündel_art = dekl->deklaration->bündel_art;
    if (bündel_art != SYN_SCHABLONE_GEWÖHNLICH &&
        (gp_anz != 2 || !sem_bündel_argumente_prüfen(
            speicher, semantik, bündel_art, typ_args[0], &konst_args[1], spanne)))
    {
        return semantik->typen.ungültig;
    }

    BIS_text_t cache_schlüssel = sem_ausprägung_schlüssel(
        speicher, vorlage_sym->datentyp, typ_args, konst_args, ist_konst, gp_anz);
    SEM_datentyp_t* gecacht = (SEM_datentyp_t*)bis_tabelle_suchen(semantik->monomorph_typen_cache, cache_schlüssel);
    if (gecacht != NULL)
    {
        // Zurückgestellt, jetzt aber als Wert gebraucht
        if (!hinter_zeiger && gecacht->bindungs_zone != NULL && gecacht->status == SPF_DATENTYP_STATUS_UNBEHANDELT)
        {
            sem_datentyp_abschließen(speicher, semantik, gecacht->symbol, gecacht, false);
        }
        else if (gecacht->art == SPF_DATENTYP_ART_BÜNDEL)
        {
            sem_impl_für_bündel_instanziieren(speicher, semantik, gecacht);
        }
        else if (gecacht->status == SPF_DATENTYP_STATUS_BEHANDELT && gecacht->generik_vorlage != NULL)
        {
            sem_impl_für_typ_instanziieren(speicher, semantik, gecacht);
        }
        return gecacht;
    }

    BIS_text_t mname = sem_ausprägung_name_eindeutig(speicher, semantik, "name:",
        sem_monomorph_name_bilden(speicher, vorlage_sym->name, gparams, typ_args, konst_args, ist_konst, gp_anz),
        cache_schlüssel);

    g32 tiefe = sem_argumente_schachtelung(vorlage_sym->datentyp, typ_args, ist_konst, gp_anz);
    // Verschachtelt sich ein Typ nur hinter Zeigern (`*K[K[T]]`), ist das gültig: an der Grenze steht
    // dort ein undurchsichtiger Platzhalter, den niemand auslegt. Verzweigen die Ketten (`*Z[Z[T]]`
    // und `*Z[H[T]]`), greift vorher die Obergrenze aller Ausprägungen und meldet es
    if (unter_zeiger && dekl->art != AST_KNOTEN_DEKLARATION_TYP_ALIAS && !semantik->generik_endlos &&
        bis_sf_anzahl(&semantik->monomorph_typen) < SEM_MAX_AUSPRÄGUNGEN &&
        sem_argumente_schachtelung(NULL, typ_args, ist_konst, gp_anz) >= SEM_MAX_GENERIK_SCHACHTELUNG)
    {
        SEM_datentyp_t* offen = sem_datentyp_schablone(speicher, dekl);
        offen->ist_undurchsichtig = true;
        offen->status = SPF_DATENTYP_STATUS_BEHANDELT;
        offen->ist_abgeschlossen = true;
        offen->monomorph_name = mname;
        offen->grenz_vorlage = vorlage_sym->datentyp;
        offen->grenz_tiefe = tiefe + 1;
        offen->modul_zone = vorlage_sym->datentyp != NULL ? vorlage_sym->datentyp->modul_zone : NULL;
        SEM_symbol_t* offen_sym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
        *offen_sym = sem_symbol_datentyp(speicher, dekl->spanne, SYM_DATENTYP, SYM_BEHANDELT, mname, offen);
        offen_sym->knoten = dekl;
        offen->symbol = offen_sym;
        bis_tabelle_setzen(speicher, semantik->monomorph_typen_cache, cache_schlüssel, offen);
        return offen;
    }
    if (!sem_ausprägung_erlaubt(speicher, semantik, vorlage_sym->name, tiefe, spanne))
    {
        return semantik->typen.ungültig;
    }

    // Bindungszone & Schranken pruefen (die Vorlage sieht die Namen ihres eigenen Moduls)
    SEM_zone_t* aufrufer_global = semantik->global;
    if (vorlage_sym->datentyp != NULL && vorlage_sym->datentyp->modul_zone != NULL)
    {
        semantik->global = vorlage_sym->datentyp->modul_zone;
    }
    SEM_zone_t* bzone = sem_generik_bindungs_zone_erstellen(
        speicher, semantik, gparams, typ_args, konst_args, ist_konst, gp_anz);
    semantik->global = aufrufer_global;
    sem_generik_schranken_prüfen(
        speicher, semantik, gparams, dekl->deklaration->wobei_schranken,
        typ_args, ist_konst, gp_anz, bzone, spanne, false);

    // Fall A: Generischer Typ-Alias `Ergebnis[T] || typ = Resultat[T; Fehler].`
    if (dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
    {
        SEM_zone_t* vorher = semantik->zone;
        semantik->zone = bzone;
        SYN_knoten_t* ziel_klon = syn_knoten_klonen(speicher, dekl->deklaration->typ_alias.ziel);
        semantik->hinter_zeiger = hinter_zeiger; // `*Alias[T]` braucht kein Layout
        SEM_datentyp_t* erg = sem_spezifizierung_analysieren(speicher, semantik, ziel_klon);
        semantik->zone = vorher;
        if (Datentyp_Gültig(erg))
        {
            bis_tabelle_setzen(speicher, semantik->monomorph_typen_cache, cache_schlüssel, erg);
            SEM_monomorph_typ_t eintrag = { .schlüssel = cache_schlüssel, .datentyp = erg };
            bis_sf_hinzufügen(speicher, &semantik->monomorph_typen, eintrag);
        }
        return erg;
    }

    // Fall B: Generische Schablone, Variante oder Vertrag
    SYN_knoten_t* klon = syn_knoten_klonen(speicher, dekl);
    SEM_zone_t* vor_bedingt = semantik->zone;
    semantik->zone = bzone;
    sem_vorlage_flachlegen(speicher, semantik, klon);
    semantik->zone = vor_bedingt;
    SEM_datentyp_t* neu_dt = (dekl->art == AST_KNOTEN_DEKLARATION_SCHABLONE)
        ? sem_datentyp_schablone(speicher, klon)
        : (dekl->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG
            ? sem_datentyp_vereinigung(speicher, klon)
            : (dekl->art == AST_KNOTEN_DEKLARATION_VERTRAG
                ? sem_datentyp_vertrag(speicher, klon)
                : sem_datentyp_variante(speicher, NULL, klon)));
    neu_dt->generik_vorlage = vorlage_sym->datentyp;
    neu_dt->modul_zone = vorlage_sym->datentyp != NULL ? vorlage_sym->datentyp->modul_zone : NULL;
    neu_dt->monomorph_name = mname;
    neu_dt->generik_typ_args = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    neu_dt->generik_konst_args = bis_feld_zgr(speicher, sizeof(g64));
    for (g32 i = 0; i < gp_anz; ++i)
    {
        bis_feld_zgr_hinzufügen(speicher, &neu_dt->generik_typ_args, &typ_args[i]);
        bis_feld_zgr_hinzufügen(speicher, &neu_dt->generik_konst_args, &konst_args[i]);
    }

    if (bündel_art != SYN_SCHABLONE_GEWÖHNLICH)
    {
        neu_dt->art = SPF_DATENTYP_ART_BÜNDEL;
        neu_dt->bündel.basis = typ_args[0];
        neu_dt->bündel.anzahl = konst_args[1];
        neu_dt->bündel.ist_maske = bündel_art == SYN_SCHABLONE_MASKE;
        // In der Definitionsprüfung kann das Element noch ein Typparameter sein
        g64 bahn = sem_enthält_generik_param(typ_args[0], 0) ? 0 : sem_datentyp_voll(typ_args[0])->größe;
        neu_dt->größe = bahn * konst_args[1] == 32 ? 32 : 16;
        neu_dt->ausrichtung = 16; // auch bei 32 Byte: geladen wird überall ohne Annahme über die Adresse
        neu_dt->status = SPF_DATENTYP_STATUS_BEHANDELT;
        neu_dt->ist_abgeschlossen = true;
    }

    SEM_symbol_t* neu_sym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    *neu_sym = sem_symbol_datentyp(speicher, dekl->spanne, SYM_DATENTYP, SYM_IN_BEHANDLUNG, mname, neu_dt);
    neu_sym->knoten = klon;
    neu_dt->symbol = neu_sym;
    klon->symbol = neu_sym;
    klon->datentyp = neu_dt;

    // VOR Analyse cachen fuer rekursive generische Typen (z. B. Liste[T] { naechster | *Liste[T]. })
    bis_tabelle_setzen(speicher, semantik->monomorph_typen_cache, cache_schlüssel, neu_dt);
    SEM_monomorph_typ_t typ_eintrag = { .schlüssel = cache_schlüssel, .datentyp = neu_dt };
    bis_sf_hinzufügen(speicher, &semantik->monomorph_typen, typ_eintrag);

    neu_dt->bindungs_zone = bzone;
    if (hinter_zeiger && semantik->layout_tiefe > 0 && neu_dt->art != SPF_DATENTYP_ART_VERTRAG &&
        neu_dt->art != SPF_DATENTYP_ART_BÜNDEL)
    {
        sem_layout_aufschieben(speicher, semantik, neu_dt);
    }
    else
    {
        sem_instanz_fertigstellen(speicher, semantik, neu_dt);
    }

    return neu_dt;
}

static SEM_datentyp_t*
sem_generik_typ_instanziieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* vorlage_sym,
    BIS_Feld(SYN_knoten_t*) syn_args,
    SPF_spanne_t spanne)
{
    if (vorlage_sym == NULL || vorlage_sym->knoten == NULL)
    {
        return semantik->typen.ungültig;
    }

    BIS_feld_t gparams = vorlage_sym->knoten->deklaration->generik_parameter;
    g32 gp_anz = bis_feld_anzahl(gparams);
    g32 arg_anz = bis_feld_anzahl(syn_args);
    // Hinter einem Zeiger warten auch die Typargumente nicht auf ihr Layout
    w32 hinter_zeiger = semantik->hinter_zeiger;
    semantik->hinter_zeiger = false;
    w32 unter_zeiger = semantik->unter_zeiger;
    semantik->unter_zeiger = false;

    if (arg_anz > gp_anz)
    {
        spf_diagnostik_melden_fehler_generik(
            speicher, semantik->diagnostik, spanne,
            bis_text("Zu viele generische Typargumente angegeben."));
        return semantik->typen.ungültig;
    }

    SEM_datentyp_t** typ_args = speicher->Anfordern(speicher, (g64)(gp_anz > 0 ? gp_anz : 1) * (g64)sizeof(SEM_datentyp_t*));
    g64* konst_args = speicher->Anfordern(speicher, (g64)(gp_anz > 0 ? gp_anz : 1) * (g64)sizeof(g64));
    w32* ist_konst = speicher->Anfordern(speicher, (g64)(gp_anz > 0 ? gp_anz : 1) * (g64)sizeof(w32));
    memset(typ_args, 0, (size_t)(gp_anz > 0 ? gp_anz : 1) * sizeof(SEM_datentyp_t*));
    memset(konst_args, 0, (size_t)(gp_anz > 0 ? gp_anz : 1) * sizeof(g64));
    memset(ist_konst, 0, (size_t)(gp_anz > 0 ? gp_anz : 1) * sizeof(w32));

    for (g32 i = 0; i < gp_anz; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        ist_konst[i] = gp->ist_konst;

        SYN_knoten_t* arg_k = (i < arg_anz) ? bis_feld_zgr_element(syn_args, i) : gp->standard_typ;
        if (arg_k == NULL)
        {
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, spanne,
                bis_text("Zu wenige generische Typargumente angegeben."));
            return semantik->typen.ungültig;
        }

        // Standard-Argumente stammen aus dem Modul der Vorlage, ausdrückliche vom Aufrufer
        SEM_zone_t* arg_vorher_zone = semantik->zone;
        if (i >= arg_anz && vorlage_sym->datentyp != NULL && vorlage_sym->datentyp->modul_zone != NULL)
        {
            semantik->zone = vorlage_sym->datentyp->modul_zone;
        }

        if (gp->ist_konst)
        {
            g64 kw = 0;
            w32 ist_bool = sem_generik_ist_bool(gp);
            SEM_datentyp_t* kdt = ist_bool
                ? sem_spezifizierung_analysieren(speicher, semantik, gp->konst_typ)
                : semantik->typen.n64;
            if (arg_k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
            {
                sem_ausdruck_analysieren(speicher, semantik, arg_k, kdt);
                if (Datentyp_Gültig(arg_k->datentyp) &&
                    (arg_k->datentyp->art == SPF_DATENTYP_ART_BOOL) != ist_bool)
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, arg_k->spanne, kdt, arg_k->datentyp);
                }
                else if (!(ist_bool ? sem_fester_bool(semantik, arg_k, &kw) : sem_konstante_ganzzahl_auswerten(arg_k, &kw)))
                {
                    spf_diagnostik_melden_fehler_generik(
                        speicher, semantik->diagnostik, arg_k->spanne,
                        bis_text("Konstanten-Generik-Argument muss zur Übersetzungszeit bekannt sein."));
                }
            }
            else if (arg_k->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER ||
                     arg_k->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
            {
                SEM_symbol_t* ksym = NULL;
                if (arg_k->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
                {
                    ksym = sem_bezeichner_analysieren(speicher, semantik, arg_k->spezifizierung->bezeichner.name);
                }
                else
                {
                    SEM_symbol_t* mod = sem_spezifizierung_modul_suchen(
                        semantik, semantik->zone, arg_k->spezifizierung->assoziiert.basis_spez, true);
                    if (mod != NULL && mod->zone != NULL)
                    {
                        BIS_text_t kname = arg_k->spezifizierung->assoziiert.name;
                        ksym = sem_modul_symbol(mod->zone, kname);
                        if (ksym == NULL)
                        {
                            sem_lokalen_namen_melden(speicher, semantik, mod->zone, kname, arg_k->spanne);
                        }
                    }
                }
                sem_verweis(semantik, arg_k->spanne, ksym);
                w32 steht_fest = ksym != NULL && ksym->hat_konst_wert;
                if (steht_fest)
                {
                    kw = ksym->konst_ganz_wert;
                }
                else if (ksym != NULL && ksym->konst_ausdruck != NULL) // `JA || wahr.`
                {
                    steht_fest = sem_fester_bool(semantik, ksym->konst_ausdruck, &kw);
                }
                if (steht_fest && Datentyp_Gültig(ksym->datentyp) &&
                    (ksym->datentyp->art == SPF_DATENTYP_ART_BOOL) != ist_bool)
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, arg_k->spanne, kdt, ksym->datentyp);
                }
                else if (steht_fest)
                {
                    // Der Wert steht in `kw`
                }
                else
                {
                    spf_diagnostik_melden_fehler_generik(
                        speicher, semantik->diagnostik, arg_k->spanne,
                        bis_text("Unbekannter Konstanten-Generik-Wert."));
                }
            }
            konst_args[i] = kw;
            typ_args[i] = semantik->typen.n64;
        }
        else
        {
            SEM_datentyp_t* adt = NULL;
            if (arg_k->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
            {
                semantik->hinter_zeiger = hinter_zeiger;
                adt = sem_spezifizierung_analysieren(speicher, semantik, arg_k);
            }
            else if (arg_k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                SEM_symbol_t* ts = hinter_zeiger
                    ? sem_zeigerziel_analysieren(speicher, semantik, arg_k->ausdruck->bezeichner.wert)
                    : sem_bezeichner_analysieren(speicher, semantik, arg_k->ausdruck->bezeichner.wert);
                sem_verweis(semantik, arg_k->spanne, ts);
                adt = (ts != NULL && ts->art == SYM_DATENTYP && !sem_alias_ist_offen(speicher, semantik, ts, arg_k->spanne))
                    ? ts->datentyp : semantik->typen.ungültig;
            }
            else
            {
                arg_k->darf_name_sein = true;
                sem_ausdruck_analysieren(speicher, semantik, arg_k, NULL);
                adt = arg_k->datentyp;
            }
            if (!Datentyp_Gültig(adt))
            {
                semantik->zone = arg_vorher_zone;
                if (!semantik->generik_endlos) // sonst nur eine Folge der schon gemeldeten Rekursion
                {
                    spf_diagnostik_melden_fehler_unbekannter_datentyp(
                        speicher, semantik->diagnostik, arg_k->spanne, bis_text("Typargument"));
                }
                return semantik->typen.ungültig;
            }
            typ_args[i] = adt;
        }
        semantik->zone = arg_vorher_zone;
    }

    return sem_generik_typ_ausprägen(
        speicher, semantik, vorlage_sym, typ_args, konst_args, ist_konst, hinter_zeiger, unter_zeiger, spanne);
}

static SEM_monomorph_routine_t*
sem_generik_routine_instanziieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* vorlage_sym,
    SEM_datentyp_t** typ_args,
    g64* konst_args,
    w32* ist_konst_mask,
    g32 arg_anzahl,
    SPF_spanne_t spanne)
{
    if (vorlage_sym == NULL || vorlage_sym->knoten == NULL) return NULL;
    SYN_knoten_t* dekl = vorlage_sym->knoten;
    BIS_feld_t gparams = dekl->deklaration->generik_parameter;
    g32 gp_anz = bis_feld_anzahl(gparams);

    if (arg_anzahl != gp_anz)
    {
        spf_diagnostik_melden_fehler_generik(
            speicher, semantik->diagnostik, spanne,
            bis_text("Anzahl der Typargumente stimmt nicht mit der generischen Routine überein."));
        return NULL;
    }
    switch (sem_anpassen(semantik, vorlage_sym, typ_args, konst_args, ist_konst_mask, gp_anz))
    {
        case SEM_ANPASSUNG_GILT: break;
        case SEM_ANPASSUNG_FEHLER: return NULL;
        case SEM_ANPASSUNG_ABGELEHNT:
        {
            BIS_text_t text = sem_texte_verbinden(speicher, bis_text("'"), vorlage_sym->name);
            text = sem_texte_verbinden(speicher, text, bis_text("' lehnt den Aufruf ab: "));
            spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne,
                sem_texte_verbinden(speicher, text, semantik->anpassung_grund));
            return NULL;
        }
    }

    BIS_text_t cache_schlüssel = sem_ausprägung_schlüssel(
        speicher, vorlage_sym, typ_args, konst_args, ist_konst_mask, gp_anz);
    SEM_monomorph_routine_t* gecacht = (SEM_monomorph_routine_t*)bis_tabelle_suchen(
        semantik->monomorph_routinen_cache, cache_schlüssel);
    if (gecacht != NULL)
    {
        return gecacht;
    }

    g32 tiefe = sem_argumente_schachtelung(NULL, typ_args, ist_konst_mask, gp_anz);
    // Jede Ausprägung analysiert ihren Rumpf im Aufruf darüber. Wachsen dabei die Typen, gilt die
    // Grenze der Kette als endlose Rekursion
    w32 kette_zu_lang = semantik->tiefe_darunter + semantik->rekursion_tiefe >= SEM_MAX_GESAMTTIEFE;
    if (kette_zu_lang && tiefe >= 4)
    {
        tiefe = SEM_MAX_GENERIK_SCHACHTELUNG;
    }
    if (!sem_ausprägung_erlaubt(speicher, semantik, vorlage_sym->name, tiefe, spanne))
    {
        return NULL;
    }
    if (kette_zu_lang)
    {
        if (!semantik->generik_endlos)
        {
            semantik->generik_endlos = true;
            char text[320];
            snprintf(text, sizeof(text),
                "Zu lange Kette generischer Ausprägungen, die einander verlangen, zuletzt »%.*s«. "
                "Endlose Rekursion?",
                (int)vorlage_sym->name.größe, vorlage_sym->name.daten);
            char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
            memcpy(kopie, text, strlen(text) + 1);
            spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text(kopie));
        }
        return NULL;
    }

    BIS_text_t schlüssel = sem_ausprägung_name_eindeutig(speicher, semantik, "routine:",
        sem_monomorph_name_bilden(speicher, vorlage_sym->name, gparams, typ_args, konst_args, ist_konst_mask, gp_anz),
        cache_schlüssel);

    // Der Rumpf sieht die Namen der Datei, die die Vorlage deklariert, nicht die des Aufrufers
    SEM_zone_t* aufrufer_global = semantik->global;
    if (vorlage_sym->zone != NULL && vorlage_sym->zone->über != NULL)
    {
        semantik->global = vorlage_sym->zone->über;
    }
    SEM_zone_t* bzone = sem_generik_bindungs_zone_erstellen(
        speicher, semantik, gparams, typ_args, konst_args, ist_konst_mask, gp_anz);
    semantik->global = aufrufer_global;
    sem_generik_schranken_prüfen(
        speicher, semantik, gparams, dekl->deklaration->wobei_schranken,
        typ_args, ist_konst_mask, gp_anz, bzone, spanne, false);

    // Eingebaute (atomare) Routinen gibt es nur für 32- und 64-Bit-Ganzzahlen
    SYN_knoten_t* routine_ausdruck = dekl->deklaration->routine.ausdruck;
    if (routine_ausdruck != NULL && routine_ausdruck->ausdruck != NULL &&
        routine_ausdruck->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE &&
        routine_ausdruck->ausdruck->routine.eingebaut <= SYN_EINGEBAUT_TAUSCHEN_WENN)
    {
        SEM_datentyp_t* t = typ_args[0];
        // Mit einem noch offenen Typparameter prüft erst die spätere Ausprägung
        if (t != NULL && t->art != SPF_DATENTYP_ART_GENERIK_PARAM &&
            (t->art != SPF_DATENTYP_ART_GANZE_ZAHL || (t->größe != 4 && t->größe != 8)))
        {
            spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, spanne,
                bis_text("Atomare Operationen gibt es nur für G32, N32, G64 und N64."));
        }
    }
    else if (routine_ausdruck != NULL && routine_ausdruck->ausdruck != NULL &&
        routine_ausdruck->ausdruck->routine.eingebaut >= SYN_EINGEBAUT_MISCHE &&
        routine_ausdruck->ausdruck->routine.eingebaut <= SYN_EINGEBAUT_POTENZ)
    {
        SEM_datentyp_t* t = typ_args[0];
        g32 rechnung = routine_ausdruck->ausdruck->routine.eingebaut;
        w32 auch_bündel = rechnung == SYN_EINGEBAUT_MISCHE || rechnung == SYN_EINGEBAUT_WURZEL ||
            (rechnung >= SYN_EINGEBAUT_BODEN && rechnung <= SYN_EINGEBAUT_ABS);
        if (sem_datentyp_ist_bündel(t) && Datentyp_Gültig(t->bündel.basis) &&
            t->bündel.basis->art != SPF_DATENTYP_ART_GANZE_ZAHL)
        {
            if (!auch_bündel)
            {
                spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, spanne,
                    bis_text("Von den mathematischen Funktionen nehmen nur Wurzel, Abs, Boden, Decke, Runde und Mische Bündel."));
            }
        }
        else if (t != NULL && t->art != SPF_DATENTYP_ART_GENERIK_PARAM && t->art != SPF_DATENTYP_ART_DEZIMAL_ZAHL)
        {
            spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, spanne,
                bis_text("Mathematische Funktionen gibt es nur für D32 und D64."));
        }
    }

    SYN_knoten_t* klon = syn_knoten_klonen(speicher, dekl);
    if (klon->deklaration->routine.ausdruck != NULL)
    {
        // Bei einer Vorlage aus `#prägen` liegt deren Bereich schon über der Bindungszone
        klon->deklaration->routine.ausdruck->ausdruck->routine.heimat_zone = NULL;
    }
    BIS_Feld(SEM_datentyp_t*) params = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    SEM_datentyp_t* r_dt = sem_datentyp_routine(speicher, params, NULL, klon);
    r_dt->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
    r_dt->ist_abgeschlossen = false;
    r_dt->monomorph_name = schlüssel;

    SEM_symbol_t* r_sym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    *r_sym = sem_symbol_datentyp(speicher, dekl->spanne, SYM_ROUTINE, SYM_IN_BEHANDLUNG, schlüssel, r_dt);
    r_sym->zone = spf_sem_zone(speicher, schlüssel, bzone);
    r_sym->knoten = klon;
    r_dt->symbol = r_sym;
    klon->symbol = r_sym;
    klon->datentyp = r_dt;
    klon->deklaration->symbol = r_sym;
    SYN_knoten_t* nk = bis_feld_zgr_element(klon->deklaration->namen, 0);
    if (nk != NULL)
    {
        nk->symbol = r_sym;
        nk->ausdruck->bezeichner.wert = schlüssel;
    }

    // Konkrete Typargumente: die Werte sind echt, auch während einer Definitionsprüfung
    w32 offene_argumente = false;
    for (g32 i = 0; i < gp_anz; ++i)
    {
        offene_argumente = offene_argumente || (ist_konst_mask != NULL && ist_konst_mask[i]
            ? semantik->in_definitionsprüfung > 0
            : sem_enthält_generik_param(typ_args[i], 0));
    }
    SEM_impl_eintrag_t* impl = vorlage_sym->methoden_impl; // eine Methode sieht `Ego` ihres `impl`
    offene_argumente = offene_argumente || (impl != NULL && sem_enthält_generik_param(impl->ziel_typ, 0));
    g32 vorher_prüfung = semantik->in_definitionsprüfung;
    w32 vorher_unentschieden = semantik->unentschieden;
    if (!offene_argumente)
    {
        semantik->in_definitionsprüfung = 0;
    }
    semantik->unentschieden = false;
    g32 meldungen_vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);
    // Aus einer Definitionsprüfung weitergereichte Werte sind auch hier nur angenommen
    for (g32 i = 0; offene_argumente && i < gp_anz; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        SEM_symbol_t* wert = ist_konst_mask != NULL && ist_konst_mask[i] && semantik->in_definitionsprüfung > 0
            ? spf_sem_zone_symbol_suchen(bzone, gp->name, false)
            : NULL;
        if (wert != NULL)
        {
            wert->ist_platzhalter = true;
        }
    }

    SEM_monomorph_routine_t* eintrag = bis_sf_anfügen(speicher, &semantik->monomorph_routinen);
    eintrag->verworfen = impl != NULL && (impl->verworfen || sem_enthält_vorläufige_closure(impl->ziel_typ, 0) ||
        sem_enthält_generik_param(impl->ziel_typ, 0));
    for (g32 i = 0; i < gp_anz; ++i)
    {
        // Mit offenem Typ entsteht sie nur beim Prüfen einer Vorlage; aufgerufen wird sie nie
        eintrag->verworfen = eintrag->verworfen || sem_enthält_vorläufige_closure(typ_args[i], 0) ||
            ((ist_konst_mask == NULL || !ist_konst_mask[i]) && sem_enthält_generik_param(typ_args[i], 0));
    }
    eintrag->schlüssel = schlüssel;
    eintrag->cache_schlüssel = cache_schlüssel;
    eintrag->deklaration = klon;
    eintrag->symbol = r_sym;
    eintrag->datentyp = r_dt;
    bis_tabelle_setzen(speicher, semantik->monomorph_routinen_cache, cache_schlüssel, eintrag);

    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_zone_t* vorher_global = semantik->global;
    SEM_datentyp_t* vorher_ego = semantik->aktuelles_ego_typ;
    SEM_impl_eintrag_t* vorher_impl = semantik->aktuelles_impl;
    if (impl != NULL)
    {
        semantik->aktuelles_ego_typ = impl->ziel_typ;
        semantik->aktuelles_impl = impl;
    }
    semantik->zone = bzone;
    semantik->global = bzone;
    g32 vorher_tiefe = semantik->rekursion_tiefe;
    semantik->rekursion_tiefe = 0;
    semantik->tiefe_darunter += vorher_tiefe;
    sem_routine_signatur_vorbereiten(speicher, semantik, r_sym, klon);
    semantik->global = vorher_global;
    SEM_symbol_t* vorher_vorlage = semantik->aktuelle_vorlage;
    w32 vorher_beschriftet = semantik->beschriftet_aufrufe;
    semantik->aktuelle_vorlage = vorlage_sym;
    semantik->beschriftet_aufrufe = false;
    sem_routine_analysieren(speicher, semantik, r_sym, klon);
    semantik->aktuelle_vorlage = vorher_vorlage;
    semantik->beschriftet_aufrufe = vorher_beschriftet;
    semantik->rekursion_tiefe = vorher_tiefe;
    semantik->tiefe_darunter -= vorher_tiefe;
    r_sym->status = SYM_BEHANDELT;
    semantik->zone = vorher_zone;
    semantik->aktuelles_ego_typ = vorher_ego;
    semantik->aktuelles_impl = vorher_impl;

    if (semantik->unentschieden)
    {
        // Erst eine spätere Ausprägung mit festen Parametern prüft den Rumpf
        sem_meldungen_verwerfen(speicher, semantik, meldungen_vorher, dekl->spanne);
        eintrag->verworfen = true;
        bis_tabelle_setzen(speicher, semantik->monomorph_routinen_cache, cache_schlüssel, NULL);
    }
    semantik->unentschieden = vorher_unentschieden;
    semantik->in_definitionsprüfung = vorher_prüfung;

    return eintrag;
}

static g32
sem_generik_index(BIS_Feld(SYN_generik_param_t*) gparams, BIS_text_t name)
{
    for (g32 i = 0; i < bis_feld_anzahl(gparams); ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if (bis_text_ist_gleich(gp->name, name))
        {
            return i;
        }
    }
    return -1;
}

// `Name[?X]`: ob X ein Typ oder eine Konstante ist, sagt der Parameter der Vorlage `Name`. Mehrfach wirkungslos.
static void
sem_generik_arten_klären(SEM_t* semantik, SEM_symbol_t* vorlage_sym, BIS_Feld(SYN_generik_param_t*) gparams)
{
    SEM_zone_t* zone = (vorlage_sym != NULL && vorlage_sym->zone != NULL && vorlage_sym->zone->über != NULL)
        ? vorlage_sym->zone->über
        : semantik->global;
    for (g32 i = 0; i < bis_feld_anzahl(gparams); ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if ((gp->vorlage_spez == NULL && gp->vorlage_name.größe == 0) || gp->ist_konst)
        {
            continue;
        }
        SEM_symbol_t* typ = gp->vorlage_spez != NULL
            ? sem_spezifizierung_symbol_suchen(semantik, zone, gp->vorlage_spez)
            : spf_sem_zone_symbol_suchen(zone, gp->vorlage_name, true);
        if (typ == NULL || typ->art != SYM_DATENTYP || typ->knoten == NULL || typ->knoten->deklaration == NULL)
        {
            continue;
        }
        BIS_feld_t tparams = typ->knoten->deklaration->generik_parameter;
        if (gp->vorlage_index < bis_feld_anzahl(tparams))
        {
            SYN_generik_param_t* tgp = bis_feld_zgr_element(tparams, gp->vorlage_index);
            if (tgp->ist_konst)
            {
                gp->ist_konst = true;
                gp->konst_typ = tgp->konst_typ;
            }
        }
    }
}

// Steht in dieser Typschreibweise ein `?`
static w32
sem_generik_hat_markierung(SYN_knoten_t* spez)
{
    if (spez == NULL || spez->kategorie != AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
    {
        return false;
    }
    SYN_spezifizierung_t* s = spez->spezifizierung;
    if (s->ist_bestimmend || s->index_bestimmend)
    {
        return true;
    }
    switch (spez->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
            for (g32 i = 0; i < bis_feld_anzahl(s->bezeichner.typ_argumente); ++i)
            {
                if (sem_generik_hat_markierung(bis_feld_zgr_element(s->bezeichner.typ_argumente, i)))
                {
                    return true;
                }
            }
            return false;

        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
            if (sem_generik_hat_markierung(s->assoziiert.basis_spez) ||
                sem_generik_hat_markierung(s->assoziiert.vertrag_spez))
            {
                return true;
            }
            for (g32 i = 0; i < bis_feld_anzahl(s->assoziiert.typ_argumente); ++i)
            {
                if (sem_generik_hat_markierung(bis_feld_zgr_element(s->assoziiert.typ_argumente, i)))
                {
                    return true;
                }
            }
            return false;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
            return sem_generik_hat_markierung(s->zeiger.basis);

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
            return sem_generik_hat_markierung(s->feld.basis);

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
            for (g32 i = 0; i < bis_feld_anzahl(s->routine.parameter); ++i)
            {
                if (sem_generik_hat_markierung(bis_feld_zgr_element(s->routine.parameter, i)))
                {
                    return true;
                }
            }
            for (g32 i = 0; i < bis_feld_anzahl(s->routine.rückgaben); ++i)
            {
                if (sem_generik_hat_markierung(
                        ((SYN_rückgabe_eintrag_t*)bis_feld_zgr_element(s->routine.rückgaben, i))->spezifizierung))
                {
                    return true;
                }
            }
            return sem_generik_hat_markierung(s->routine.rückgabe);

        default:
            return false;
    }
}

static void sem_generik_unifizieren(
    SYN_knoten_t* param_spez,
    SEM_datentyp_t* arg_dt,
    BIS_Feld(SYN_generik_param_t*) gparams,
    SEM_datentyp_t** gebunden_typen,
    g64* gebunden_konst,
    w32* gebunden_mask);

static void
sem_generik_unifizieren_targs(
    BIS_feld_t targs,
    SEM_datentyp_t* arg_dt,
    BIS_Feld(SYN_generik_param_t*) gparams,
    SEM_datentyp_t** gebunden_typen,
    g64* gebunden_konst,
    w32* gebunden_mask)
{
    g32 ta_anz = bis_feld_anzahl(targs);
    if (ta_anz == 0 || arg_dt->generik_vorlage == NULL ||
        bis_feld_anzahl(arg_dt->generik_typ_args) != ta_anz)
    {
        return;
    }
    for (g32 k = 0; k < ta_anz; ++k)
    {
        SYN_knoten_t* ta = bis_feld_zgr_element(targs, k);
        if (ta->kategorie != AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
        {
            continue;
        }
        g32 i = ta->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER && ta->spezifizierung->ist_bestimmend
            ? sem_generik_index(gparams, ta->spezifizierung->bezeichner.name)
            : -1;
        if (i >= 0 && ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, i))->ist_konst)
        {
            if (!gebunden_mask[i])
            {
                gebunden_konst[i] = *(g64*)bis_feld_zgr_element(arg_dt->generik_konst_args, k);
                gebunden_mask[i] = true;
            }
            continue;
        }
        SEM_datentyp_t* konkret = *(SEM_datentyp_t**)bis_feld_zgr_element(arg_dt->generik_typ_args, k);
        sem_generik_unifizieren(ta, konkret, gparams, gebunden_typen, gebunden_konst, gebunden_mask);
    }
}

// Bindet die Generik-Parameter aus dem Typ eines Arguments, nur an den mit `?` markierten Stellen
static void
sem_generik_unifizieren(
    SYN_knoten_t* param_spez,
    SEM_datentyp_t* arg_dt,
    BIS_Feld(SYN_generik_param_t*) gparams,
    SEM_datentyp_t** gebunden_typen,
    g64* gebunden_konst,
    w32* gebunden_mask)
{
    if (!Spezifizierung_Gültig(param_spez) || !Datentyp_Gültig(arg_dt)) return;

    switch (param_spez->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            if (param_spez->spezifizierung->ist_bestimmend)
            {
                g32 i = sem_generik_index(gparams, param_spez->spezifizierung->bezeichner.name);
                if (i >= 0 && !gebunden_mask[i] &&
                    !((SYN_generik_param_t*)bis_feld_zgr_element(gparams, i))->ist_konst)
                {
                    gebunden_typen[i] = arg_dt;
                    gebunden_mask[i] = true;
                }
                return;
            }
            // Generischer Container wie `Option[?T]` oder `Liste[?T]`
            sem_generik_unifizieren_targs(
                param_spez->spezifizierung->bezeichner.typ_argumente,
                arg_dt, gparams, gebunden_typen, gebunden_konst, gebunden_mask);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
        {
            // Generischer Container aus einem Modul: `G/Ring[?T; ?N]`
            sem_generik_unifizieren_targs(
                param_spez->spezifizierung->assoziiert.typ_argumente,
                arg_dt, gparams, gebunden_typen, gebunden_konst, gebunden_mask);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            if (arg_dt->art == SPF_DATENTYP_ART_ZEIGER && arg_dt->zeiger.basis != NULL)
            {
                sem_generik_unifizieren(param_spez->spezifizierung->zeiger.basis, arg_dt->zeiger.basis,
                    gparams, gebunden_typen, gebunden_konst, gebunden_mask);
            }
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            if (arg_dt->art == SPF_DATENTYP_ART_FELD && arg_dt->feld.basis != NULL)
            {
                sem_generik_unifizieren(param_spez->spezifizierung->feld.basis, arg_dt->feld.basis,
                    gparams, gebunden_typen, gebunden_konst, gebunden_mask);
                if (param_spez->spezifizierung->index_bestimmend && arg_dt->feld.anzahl >= 0)
                {
                    g32 i = sem_generik_index(
                        gparams, param_spez->spezifizierung->feld.index->ausdruck->bezeichner.wert);
                    if (i >= 0 && !gebunden_mask[i])
                    {
                        gebunden_konst[i] = arg_dt->feld.anzahl;
                        gebunden_mask[i] = true;
                    }
                }
            }
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            if (arg_dt->art != SPF_DATENTYP_ART_ROUTINE)
            {
                return;
            }
            BIS_feld_t sp = param_spez->spezifizierung->routine.parameter;
            for (g32 i = 0; i < bis_feld_anzahl(sp) && i < bis_feld_anzahl(arg_dt->routine.parameter); ++i)
            {
                sem_generik_unifizieren(bis_feld_zgr_element(sp, i),
                    *(SEM_datentyp_t**)bis_feld_zgr_element(arg_dt->routine.parameter, i),
                    gparams, gebunden_typen, gebunden_konst, gebunden_mask);
            }
            BIS_feld_t sr = param_spez->spezifizierung->routine.rückgaben;
            g32 rückgaben = bis_feld_anzahl(sr);
            for (g32 i = 0; rückgaben > 1 && rückgaben == sem_routine_rückgaben_anzahl(arg_dt) && i < rückgaben; ++i)
            {
                sem_generik_unifizieren(((SYN_rückgabe_eintrag_t*)bis_feld_zgr_element(sr, i))->spezifizierung,
                    sem_routine_rückgabe(arg_dt, i), gparams, gebunden_typen, gebunden_konst, gebunden_mask);
            }
            if (rückgaben <= 1 && arg_dt->routine.rückgabe != NULL)
            {
                sem_generik_unifizieren(param_spez->spezifizierung->routine.rückgabe, arg_dt->routine.rückgabe,
                    gparams, gebunden_typen, gebunden_konst, gebunden_mask);
            }
        } break;

        default:
            break;
    }
}

// Löst die Argumente für `?T | typ` und `?n | G32` aus der Argumentliste; je Aufrufknoten genau einmal.
// Sie stehen danach in der Reihenfolge ihrer Generik-Parameter in `erstellungszeit_argumente`. `davor`: Argumente,
// die `argument_position` nicht zählt (1 für `ego` in `Vertrag/M(&x; …)`).
static w32
sem_erstellungszeit_argumente_trennen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_Feld(SYN_generik_param_t*) gparams,
    SYN_ausdruck_t* ausdruck,
    g32 davor,
    SPF_spanne_t spanne)
{
    if (ausdruck->aufruf.argumente_getrennt)
    {
        return true;
    }
    g32 gp_anz = bis_feld_anzahl(gparams);
    g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
    BIS_Feld(SYN_knoten_t*) erstellungszeit = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    w32 gebraucht = false;
    for (g32 i = 0; i < gp_anz; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if (gp->argument_position < 0)
        {
            continue;
        }
        gebraucht = true;
        if (gp->argument_position + davor >= arg_anz)
        {
            char buf[256];
            int n = snprintf(buf, sizeof(buf), "Für den Parameter '?%.*s' fehlt das Argument.",
                (int)gp->name.größe, gp->name.daten);
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, spanne, sem_text_kopieren(speicher, buf, n > 0 ? (g64)n : 0));
            return false;
        }
        bis_feld_zgr_hinzufügen(
            speicher, &erstellungszeit,
            bis_feld_zgr_element(ausdruck->aufruf.argumente, gp->argument_position + davor));
    }
    if (!gebraucht)
    {
        return true;
    }

    BIS_Feld(SYN_knoten_t*) übrig = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    for (g32 a = 0; a < arg_anz; ++a)
    {
        w32 herausgelöst = false;
        for (g32 i = 0; i < gp_anz && !herausgelöst; ++i)
        {
            g32 position = ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, i))->argument_position;
            herausgelöst = position >= 0 && position + davor == a;
        }
        if (!herausgelöst)
        {
            bis_feld_zgr_hinzufügen(speicher, &übrig, bis_feld_zgr_element(ausdruck->aufruf.argumente, a));
        }
    }
    ausdruck->aufruf.argumente = übrig;
    ausdruck->aufruf.erstellungszeit_argumente = erstellungszeit;
    ausdruck->aufruf.argumente_getrennt = true;
    return true;
}

// Liest ein Argument als Typ: `Punkt`, `*G32`, `Liste[G32]`, `Modul/Typ` kommen als Ausdruck, der Rest
// als Typschreibweise. NULL, wenn es kein Typ sein kann.
static SYN_knoten_t*
sem_ausdruck_als_typ(BIS_speicher_t* speicher, SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->kategorie != AST_KNOTEN_KATEGORIE_AUSDRUCK)
    {
        return knoten;
    }
    SYN_ausdruck_t* a = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_TYP:
            return a->typ.spezifizierung;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return sem_ausdruck_als_typ(speicher, a->klammer.ausdruck);

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            SYN_knoten_t* spez = syn_spezifizierung_bezeichner(speicher, knoten->spanne, a->bezeichner.wert);
            spez->spezifizierung->bezeichner.typ_argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            return spez;
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            if (a->unär.op != AST_AUSDRUCK_UNÄR_DEREF) return NULL;
            SYN_knoten_t* basis = sem_ausdruck_als_typ(speicher, a->unär.ausdruck);
            return basis != NULL ? syn_spezifizierung_zeiger(speicher, knoten->spanne, basis) : NULL;
        }

        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
        {
            w32 ist_index = knoten->art == AST_KNOTEN_AUSDRUCK_INDEX;
            SYN_knoten_t* basis = ist_index ? a->index.basis : a->generik_instanz.basis;
            SYN_knoten_t* spez = sem_ausdruck_als_typ(speicher, basis);
            BIS_feld_t* ziel_targs = NULL;
            if (spez != NULL && spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
            {
                ziel_targs = &spez->spezifizierung->bezeichner.typ_argumente;
            }
            else if (spez != NULL && spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
            {
                ziel_targs = &spez->spezifizierung->assoziiert.typ_argumente;
            }
            else
            {
                return NULL;
            }
            g32 anzahl = ist_index ? 1 : bis_feld_anzahl(a->generik_instanz.typ_argumente);
            for (g32 i = 0; i < anzahl; ++i)
            {
                SYN_knoten_t* arg = ist_index ? a->index.index : bis_feld_zgr_element(a->generik_instanz.typ_argumente, i);
                SYN_knoten_t* als_typ = sem_ausdruck_als_typ(speicher, arg);
                // Konstante Argumente (`Matrix[G32; 4]`) bleiben Ausdrücke
                bis_feld_zgr_hinzufügen(
                    speicher, ziel_targs, als_typ != NULL ? als_typ : arg);
            }
            spez->spanne = knoten->spanne;
            return spez;
        }

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = sem_ausdruck_als_typ(speicher, a->eigenschaft.basis);
            SYN_knoten_t* name = a->eigenschaft.eigenschaft;
            if (basis == NULL || name == NULL || name->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                return NULL;
            }
            return syn_spezifizierung_assoziiert(
                speicher, knoten->spanne, basis, NULL, name->ausdruck->bezeichner.wert);
        }

        default:
            return NULL;
    }
}

// Typ eines Arguments für `?T | typ`
static SEM_datentyp_t*
sem_generik_typ_argument(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* argument)
{
    SYN_knoten_t* spez = sem_ausdruck_als_typ(speicher, argument);
    if (spez == NULL)
    {
        spf_diagnostik_melden_fehler_generik(
            speicher, semantik->diagnostik, argument->spanne, bis_text("An dieser Stelle wird ein Typ erwartet."));
        return semantik->typen.ungültig;
    }
    return sem_spezifizierung_analysieren(speicher, semantik, spez);
}

// Wert eines Arguments für `?n | G32`; er muss beim Erstellen feststehen
static w32
sem_generik_wert_argument(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_generik_param_t* gp,
    SYN_knoten_t* argument,
    g64* wert)
{
    SEM_datentyp_t* typ = sem_spezifizierung_analysieren(speicher, semantik, gp->konst_typ);
    if (!Datentyp_Gültig(typ))
    {
        return false;
    }
    sem_ausdruck_analysieren(speicher, semantik, argument, typ);
    if (!Datentyp_Gültig(argument->datentyp))
    {
        return false;
    }
    if (!sem_wert_passt(speicher, semantik, typ, argument))
    {
        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
            speicher, semantik->diagnostik, argument->spanne, typ, argument->datentyp);
        return false;
    }
    if (!sem_fester_bool(semantik, argument, wert) && !sem_konstante_ganzzahl_auswerten(argument, wert))
    {
        spf_diagnostik_melden_fehler_generik(
            speicher, semantik->diagnostik, argument->spanne,
            bis_text("Dieses Argument muss beim Erstellen feststehen (Literal oder Konstanten-Parameter)."));
        return false;
    }
    return true;
}

// Der Name samt Schranken. Er muss feststehen, bevor die Schranken aufgelöst werden: Dabei entstehen schon
// Ausprägungen mit den Parametern davor (`?S | Folge[T]`), und die müssen im Rumpf dieselben sein.
static BIS_text_t
sem_generik_param_identität(BIS_speicher_t* speicher, SEM_t* semantik, SYN_generik_param_t* param)
{
    BIS_text_t erg = param->name;
    for (g32 i = 0; i < bis_feld_anzahl(param->schranken); ++i)
    {
        const SYN_knoten_t* sc = bis_feld_zgr_element(param->schranken, i);
        // Gleich heißende Verträge verschiedener Module unterscheidet ihr Datentyp
        if (sc->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
        {
            const SEM_symbol_t* sym = spf_sem_zone_symbol_suchen(
                semantik->zone, sc->spezifizierung->bezeichner.name, true);
            char adresse[40];
            int n = snprintf(adresse, sizeof(adresse), "|%p", sym != NULL ? (void*)sym->datentyp : NULL);
            erg = sem_texte_verbinden(speicher, erg, sem_text_kopieren(speicher, adresse, n > 0 ? (g64)n : 0));
        }
        erg = sem_texte_verbinden(speicher, erg, bis_text("|"));
        erg = sem_texte_verbinden(speicher, erg, spf_spanne_text_kopieren(speicher, sc->spanne));
    }
    return erg;
}

static void
sem_generik_routine_definition_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SYN_knoten_t* dekl)
{
    if (symbol == NULL || dekl == NULL) return;
    if (dekl->deklaration->routine.ausdruck->ausdruck->routine.heimat_zone != NULL)
    {
        return; // `#prägen`: den Rumpf hat schon das Ziel geprüft
    }
    if (bis_text_ist_gleich(spf_stelle_datei(&dekl->spanne.von), bis_text(SPF_QUELLE_ANPASSEN)))
    {
        return; // der Block eines `#anpassen` läuft nur mit festen Typen und darf alles rufen, was diese haben
    }
    BIS_feld_t gparams = dekl->deklaration->generik_parameter;
    g32 gp_anz = bis_feld_anzahl(gparams);
    if (gp_anz == 0) return;

    sem_generik_arten_klären(semantik, symbol, gparams);

    w32 vorher_unentschieden = semantik->unentschieden;
    semantik->unentschieden = false;
    semantik->in_definitionsprüfung += 1;
    g32 meldungen_vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);

    SEM_zone_t* def_zone = spf_sem_zone(speicher, bis_text("generik_def"), semantik->global);
    SEM_datentyp_t** param_dts = speicher->Anfordern(speicher, (g64)gp_anz * (g64)sizeof(SEM_datentyp_t*));

    for (g32 i = 0; i < gp_anz; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if (gp->ist_konst)
        {
            SEM_datentyp_t* kdt = gp->konst_typ != NULL
                ? sem_spezifizierung_analysieren(speicher, semantik, gp->konst_typ)
                : semantik->typen.n64;
            if (Datentyp_Gültig(kdt) && !sem_datentyp_ist_ganzzahl(kdt) && kdt->art != SPF_DATENTYP_ART_BOOL)
            {
                spf_diagnostik_melden_fehler_generik(
                    speicher, semantik->diagnostik, gp->spanne,
                    bis_text("Beim Erstellen feststehende Werte gibt es nur als Ganzzahl oder Bool."));
            }
            SEM_symbol_t ksym = sem_symbol_datentyp(speicher, gp->spanne, SYM_KONSTANTE, SYM_BEHANDELT, gp->name, kdt);
            ksym.hat_konst_wert = true;
            ksym.konst_ganz_wert = 1;
            ksym.ist_platzhalter = true;
            sem_registrieren_symbol(speicher, semantik, def_zone, ksym.name, &ksym);
            sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne, SPF_NAME_PARAMETER, kdt);
            param_dts[i] = kdt;
        }
        else
        {
            SEM_datentyp_t* tp = sem_datentyp_generik_param(speicher, gp->name, i);
            tp->generik_param.identität = sem_generik_param_identität(speicher, semantik, gp);
            for (g32 s = 0; s < bis_feld_anzahl(gp->schranken); ++s)
            {
                SYN_knoten_t* sc = bis_feld_zgr_element(gp->schranken, s);
                SEM_zone_t* außen = semantik->zone;
                semantik->zone = def_zone;
                // `?T | Box` wird erst am Aufruf geprüft; im Rumpf bleibt T undurchschaut
                if (sem_generik_schranke_vorlage(semantik, sc) == NULL)
                {
                    SEM_datentyp_t* vdt = sem_spezifizierung_analysieren(speicher, semantik, sc);
                    if (Datentyp_Gültig(vdt) && vdt->art == SPF_DATENTYP_ART_VERTRAG)
                    {
                        bis_feld_zgr_hinzufügen(speicher, &tp->generik_param.schranken, &vdt);
                    }
                    else if (Datentyp_Gültig(vdt))
                    {
                        spf_diagnostik_melden_fehler_generik(
                            speicher, semantik->diagnostik, sc->spanne,
                            bis_text("Eine Schranke ist ein vertrag oder eine generische schablone bzw. variante."));
                    }
                }
                semantik->zone = außen;
            }
            SEM_symbol_t tsym = sem_symbol_datentyp(speicher, gp->spanne, SYM_DATENTYP, SYM_BEHANDELT, gp->name, tp);
            SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, def_zone, tsym.name, &tsym);
            tp->symbol = reg;
            sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne, SPF_NAME_TYPPARAMETER, tp);
            param_dts[i] = tp;
        }
    }

    // wobei-Schranken ebenfalls an die Generik-Typparameter heften
    SEM_zone_t* vorher_zone = semantik->zone;
    semantik->zone = def_zone;
    BIS_feld_t wobei = dekl->deklaration->wobei_schranken;
    for (g32 w = 0; w < bis_feld_anzahl(wobei); ++w)
    {
        SYN_wobei_schranke_t* ws = bis_feld_zgr_element(wobei, w);
        SEM_datentyp_t* zdt = sem_spezifizierung_analysieren(speicher, semantik, ws->ziel_spez);
        if (Datentyp_Gültig(zdt) && zdt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
        {
            for (g32 s = 0; s < bis_feld_anzahl(ws->schranken); ++s)
            {
                SYN_knoten_t* sc = bis_feld_zgr_element(ws->schranken, s);
                SEM_datentyp_t* vdt = sem_spezifizierung_analysieren(speicher, semantik, sc);
                if (Datentyp_Gültig(vdt) && vdt->art == SPF_DATENTYP_ART_VERTRAG)
                {
                    bis_feld_zgr_hinzufügen(speicher, &zdt->generik_param.schranken, &vdt);
                }
            }
        }
    }

    // Geklonte Routine gegen die abstrakten Generik-Typparameter pruefen (Definition-Site-Checking!)
    SYN_knoten_t* klon = syn_knoten_klonen(speicher, dekl);
    BIS_Feld(SEM_datentyp_t*) params = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    SEM_datentyp_t* r_dt = sem_datentyp_routine(speicher, params, NULL, klon);
    r_dt->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
    SEM_symbol_t r_sym = sem_symbol_datentyp(speicher, dekl->spanne, SYM_ROUTINE, SYM_IN_BEHANDLUNG, symbol->name, r_dt);
    r_sym.zone = spf_sem_zone(speicher, symbol->name, def_zone);

    SEM_zone_t* vorher_global = semantik->global;
    semantik->global = def_zone;
    sem_routine_signatur_vorbereiten(speicher, semantik, &r_sym, klon);
    semantik->global = vorher_global;
    w32 vorher_beschriftet = semantik->beschriftet_aufrufe;
    semantik->beschriftet_aufrufe = true;
    sem_routine_analysieren(speicher, semantik, &r_sym, klon);
    semantik->beschriftet_aufrufe = vorher_beschriftet;
    anpassen_verweise_melden(semantik, def_zone, dekl->deklaration->routine.ausdruck->ausdruck->routine.anpassen);
    dekl->deklaration->aufrufe_geklärt = true;
    semantik->zone = vorher_zone;

    // Hängt ein `#wenn` an den Parametern, wird die Routine nur je Ausprägung geprüft
    if (semantik->unentschieden)
    {
        sem_meldungen_verwerfen(speicher, semantik, meldungen_vorher, dekl->spanne);
    }
    semantik->unentschieden = vorher_unentschieden;
    semantik->in_definitionsprüfung -= 1;
}

static void
sem_alle_impls_vorbereiten(BIS_speicher_t* speicher, SEM_t* semantik)
{
    n64 anz = bis_sf_anzahl(&semantik->impls);
    for (n64 i = 0; i < anz; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (!imp->ist_generisch_vorlage)
        {
            sem_impl_eintrag_vorbereiten(speicher, semantik, imp, NULL);
        }
    }
    semantik->impls_erfasst = true;
}

// Die `#annahme` des Vertrags für den Zieltyp eines `impl`. Gemeldet wird am `impl`: dort steht der Typ, der
// nicht passt
static void
sem_vertrag_annahmen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* imp)
{
    SYN_knoten_t* dekl = imp->vertrag_typ->generik_vorlage != NULL
        ? imp->vertrag_typ->generik_vorlage->deklaration : imp->vertrag_typ->deklaration;
    if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_VERTRAG || imp->vertrag_zone == NULL)
    {
        return;
    }
    BIS_Feld(SYN_knoten_t*) annahmen = dekl->deklaration->vertrag.ausdruck->ausdruck->vertrag.annahmen;
    if (bis_feld_anzahl(annahmen) == 0)
    {
        return;
    }
    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_datentyp_t* vorher_ego = semantik->aktuelles_ego_typ;
    SEM_impl_eintrag_t* vorher_impl = semantik->aktuelles_impl;
    semantik->zone = imp->vertrag_zone;
    semantik->aktuelles_ego_typ = imp->ziel_typ;
    semantik->aktuelles_impl = imp;
    for (g32 i = 0; i < bis_feld_anzahl(annahmen); ++i)
    {
        SYN_knoten_t* annahme = syn_knoten_klonen(speicher, bis_feld_zgr_element(annahmen, i));
        w32 wahr = false;
        if (!sem_bedingt_entscheiden(speicher, semantik, annahme, &wahr) || wahr)
        {
            continue;
        }
        SYN_knoten_t* fehler = bis_feld_zgr_element(annahme->anweisung->bedingt.sonst, 0);
        BIS_text_t meldung = fehler->anweisung->fehler.meldung;
        BIS_text_t vn = sem_typ_kurzname(speicher, imp->vertrag_typ);
        BIS_text_t zn = sem_typ_kurzname(speicher, imp->ziel_typ);
        static const char* const format = "»%.*s« erfüllt eine Annahme des Vertrags »%.*s« nicht: %.*s";
        g64 platz = (g64)strlen(format) + zn.größe + vn.größe + meldung.größe + 1;
        char* text = speicher->Anfordern(speicher, platz);
        snprintf(text, (size_t)platz, format, (int)zn.größe, zn.daten, (int)vn.größe, vn.daten,
            (int)meldung.größe, meldung.daten);
        spf_diagnostik_melden_fehler_vertrag(speicher, semantik->diagnostik, imp->deklaration->spanne, bis_text(text));
    }
    semantik->zone = vorher_zone;
    semantik->aktuelles_ego_typ = vorher_ego;
    semantik->aktuelles_impl = vorher_impl;
}

// Läuft erst, wenn alle `impl` und Ausprägungen feststehen: die Lage in der Datei darf nicht zählen.
// Verlangt eine eigene `impl` des Super-Vertrags, denn die des Sub-Vertrags liefert dessen Methoden nicht.
static void
sem_super_verträge_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        // Aus Modulen übernommene sind dort schon geprüft. Mit offenen Parametern kann eine bedingte
        // `impl` des Super-Vertrags noch fehlen; die konkreten Ausprägungen werden geprüft
        if (imp->super_geprüft || imp->ist_generisch_vorlage || imp->verworfen || imp->ziel_typ == NULL ||
            imp->vertrag_typ == NULL || imp->vertrag_typ->art != SPF_DATENTYP_ART_VERTRAG ||
            sem_enthält_generik_param(imp->ziel_typ, 0))
        {
            continue;
        }
        imp->super_geprüft = true;
        // Im Teilprogramm einer Bedingung sind nicht alle `impl` da; das Hauptprogramm prüft dieselben
        if (!semantik->ist_teilprogramm)
        {
            sem_vertrag_annahmen_prüfen(speicher, semantik, imp);
        }
        BIS_feld_t supers = imp->vertrag_typ->vertrag.super_verträge;
        for (g32 s = 0; s < bis_feld_anzahl(supers); ++s)
        {
            SEM_datentyp_t* sv = *(SEM_datentyp_t**)bis_feld_zgr_element(supers, s);
            if (sem_impl_suchen(semantik, imp->ziel_typ, sv) != NULL ||
                sem_vertrag_erben(semantik, imp->ziel_typ, sv) != NULL)
            {
                continue;
            }
            BIS_text_t sn = sem_typ_kurzname(speicher, sv);
            BIS_text_t zn = sem_typ_kurzname(speicher, imp->ziel_typ);
            BIS_text_t vn = sem_typ_kurzname(speicher, imp->vertrag_typ);
            char buf[512];
            int n = snprintf(buf, sizeof(buf), "»impl %.*s für %.*s« verlangt auch »impl %.*s für %.*s«.",
                (int)vn.größe, vn.daten, (int)zn.größe, zn.daten,
                (int)sn.größe, sn.daten, (int)zn.größe, zn.daten);
            spf_diagnostik_melden_fehler_vertrag(
                speicher, semantik->diagnostik, imp->deklaration->spanne,
                sem_text_kopieren(speicher, buf, n > 0 ? (g64)strlen(buf) : 0));
        }
    }
}

static void
sem_alle_impls_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    // Schleife mit dynamischer Obergrenze, da beim Analysieren neue generische impls entstehen koennen
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (!imp->ist_generisch_vorlage && !imp->ist_analysiert)
        {
            sem_impl_eintrag_analysieren(speicher, semantik, imp, NULL);
        }
    }
}
