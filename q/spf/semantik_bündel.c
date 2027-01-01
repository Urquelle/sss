// Operatoren, Index, Literale und eingebaute Methoden von `Bündel[T; N]` und `Maske[T; N]` (k/bündel.md; Teil von
// spf/semantik.c). Die Schablonen selbst prägt sem_generik_typ_ausprägen aus; was hier erlaubt ist, setzt der Senker
// am Ort in IR-Befehle um.

static void
sem_bündel_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, spanne,
        spf_fehler(speicher, bis_text((char*)text), SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL));
}

// `v[i]` auf einem Bündel
static w32
sem_ist_bündelbahn(SYN_knoten_t* knoten)
{
    knoten = sem_ohne_klammern(knoten);
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_INDEX)
    {
        return false;
    }
    SYN_knoten_t* basis = knoten->ausdruck->index.basis;
    return basis != NULL && basis->datentyp != NULL && basis->datentyp->art == SPF_DATENTYP_ART_BÜNDEL;
}

// Die Maske, die ein Vergleich von Bündeln des Typs `dt` liefert
static SEM_datentyp_t*
sem_bündel_masken_typ(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* dt, SPF_spanne_t spanne)
{
    SEM_symbol_t* vorlage = dt->modul_zone != NULL ? sem_modul_symbol(dt->modul_zone, bis_text("Maske")) : NULL;
    if (vorlage == NULL || vorlage->knoten == NULL)
    {
        return semantik->typen.ungültig;
    }
    SEM_datentyp_t* bahn = semantik->typen.n8;
    switch (dt->bündel.basis->größe)
    {
        case 2: bahn = semantik->typen.n16; break;
        case 4: bahn = semantik->typen.n32; break;
        case 8: bahn = semantik->typen.n64; break;
        default: break;
    }
    SEM_datentyp_t* typ_args[2] = { bahn, semantik->typen.n64 };
    g64 konst_args[2] = { 0, dt->bündel.anzahl };
    w32 ist_konst[2] = { false, true };
    return sem_generik_typ_ausprägen(speicher, semantik, vorlage, typ_args, konst_args, ist_konst, false, false, spanne);
}

// Eine Zahl neben dem Bündel `bündel` gilt für jede Bahn
static w32
sem_bündel_zahl_anpassen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* zahl, SEM_datentyp_t* bündel)
{
    SEM_datentyp_t* bahn = bündel->bündel.basis;
    if (!sem_datentyp_ist_arithmetisch(zahl->datentyp))
    {
        sem_bündel_melden(speicher, semantik, zahl->spanne, "Neben einem Bündel steht ein Bündel desselben Typs oder eine Zahl.");
        return false;
    }
    sem_untypisiert_umtypen(speicher, semantik, zahl, bahn, true);
    if (!sem_datentypen_kompatibel(bahn, zahl->datentyp, false))
    {
        sem_bündel_melden(speicher, semantik, zahl->spanne, "Die Zahl passt nicht in die Bahnen des Bündels; umwandeln wie in 'D32(x)'.");
        return false;
    }
    return true;
}

// NULL, wenn es den Rechenoperator für diese Bahnen gibt
static const char*
sem_bündel_operator_grund(g32 op, SEM_datentyp_t* bahn)
{
    w32 ganz = bahn->art == SPF_DATENTYP_ART_GANZE_ZAHL;
    switch (op)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:
            return NULL;
        case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:
        case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:
            return ganz ? NULL : "Umbrechend rechnen nur ganze Zahlen; für D32 und D64 gelten »+« und »-«.";
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:
        case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:
            if (!ganz)
            {
                return op == AST_AUSDRUCK_BINÄR_MULTIPLIKATION ? NULL : "Umbrechend rechnen nur ganze Zahlen; für D32 und D64 gilt »*«.";
            }
            if (bahn->größe == 1)
            {
                return "8-Bit-Bahnen kann der Prozessor nicht malnehmen: erst mit »ErweitereUnten« und »ErweitereOben« verbreitern.";
            }
            return bahn->größe == 8
                ? "64-Bit-Bahnen kann der Prozessor nicht malnehmen: die Bahnen einzeln rechnen, etwa 'v[0] * w[0]'." : NULL;
        case AST_AUSDRUCK_BINÄR_DIVISION:
            return ganz ? "Ganzzahlige Bahnen kann der Prozessor nicht teilen: durch Zweierpotenzen teilt »Bit/SchiebeRechts«, sonst in D32 "
                          "oder D64 umwandeln." : NULL;
        case AST_AUSDRUCK_BINÄR_MODULO:
            return "»%« gibt es für Bündel nicht: Bei Zweierpotenzen liefert »Und« den Rest, etwa 'v/Und(N32x4/Alle(7))'.";
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS:
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS:
            if (!ganz)
            {
                return "Verschieben lassen sich nur ganze Zahlen.";
            }
            return bahn->größe == 1
                ? "8-Bit-Bahnen kann der Prozessor nicht verschieben: erst mit »ErweitereUnten« und »ErweitereOben« verbreitern."
                : NULL;
        default:
            return "Diesen Operator gibt es für Bündel nicht.";
    }
}

// Typ von `links op rechts`, wenn mindestens eine Seite ein Bündel oder eine Maske ist
static SEM_datentyp_t*
sem_bündel_ergebnis_typ(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    g32 op,
    SYN_knoten_t* links,
    SYN_knoten_t* rechts,
    SPF_spanne_t spanne)
{
    if (!Datentyp_Gültig(links->datentyp) || !Datentyp_Gültig(rechts->datentyp))
    {
        return semantik->typen.ungültig;
    }
    SEM_datentyp_t* links_dt = links->datentyp;
    SEM_datentyp_t* rechts_dt = rechts->datentyp;
    w32 links_ist_bündel = links_dt->art == SPF_DATENTYP_ART_BÜNDEL;
    w32 rechts_ist_bündel = rechts_dt->art == SPF_DATENTYP_ART_BÜNDEL;
    SEM_datentyp_t* bündel = links_ist_bündel ? links_dt : rechts_dt;

    // Über einen offenen Typparameter entscheidet erst die Ausprägung
    if ((links_ist_bündel && sem_enthält_generik_param(links_dt->bündel.basis, 0)) ||
        (rechts_ist_bündel && sem_enthält_generik_param(rechts_dt->bündel.basis, 0)) ||
        links_dt->art == SPF_DATENTYP_ART_GENERIK_PARAM || rechts_dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        semantik->unentschieden = true;
        return bündel;
    }

    if (sem_ist_logisch(op))
    {
        if (!sem_datentyp_ist_maske(links_dt) || !sem_datentyp_ist_maske(rechts_dt) ||
            !sem_datentypen_kompatibel(links_dt, rechts_dt, false))
        {
            sem_bündel_melden(speicher, semantik, spanne,
                "»∧« und »∨« verknüpfen eine Maske nur mit einer Maske gleich vieler Bahnen; »JedeWahr()« und »EineWahr()« "
                "machen aus einer Maske ein Bool.");
            return semantik->typen.ungültig;
        }
        return links_dt;
    }
    if (sem_datentyp_ist_maske(links_dt) || sem_datentyp_ist_maske(rechts_dt))
    {
        sem_bündel_melden(speicher, semantik, spanne,
            "Masken kennen nur »∧«, »∨« und »¬«; »Wähle(a; b)« macht aus einer Maske wieder Zahlen.");
        return semantik->typen.ungültig;
    }

    w32 vergleich = op >= AST_AUSDRUCK_BINÄR_GLEICH && op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH;
    const char* grund = vergleich ? NULL : sem_bündel_operator_grund(op, bündel->bündel.basis);
    if (grund != NULL)
    {
        sem_bündel_melden(speicher, semantik, spanne, grund);
        return semantik->typen.ungültig;
    }
    if (op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS || op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS)
    {
        if (!links_ist_bündel || !sem_datentyp_ist_ganzzahl(rechts_dt))
        {
            sem_bündel_melden(speicher, semantik, rechts->spanne,
                "Die Weite ist eine ganze Zahl und gilt für alle Bahnen, etwa 'Bit/SchiebeRechts(v; 8)'.");
            return semantik->typen.ungültig;
        }
        sem_untypisiert_umtypen(speicher, semantik, rechts, semantik->typen.g32, true);
        return links_dt;
    }

    if (links_ist_bündel && rechts_ist_bündel)
    {
        if (!sem_datentypen_kompatibel(links_dt, rechts_dt, false))
        {
            sem_bündel_melden(speicher, semantik, spanne,
                "Beide Bündel brauchen denselben Typ: »Von« wandelt die Zahlen um, »Umgedeutet« liest dieselben Bits anders.");
            return semantik->typen.ungültig;
        }
    }
    else if (!sem_bündel_zahl_anpassen(speicher, semantik, links_ist_bündel ? rechts : links, bündel))
    {
        return semantik->typen.ungültig;
    }
    return vergleich ? sem_bündel_masken_typ(speicher, semantik, bündel, spanne) : bündel;
}

static void
sem_bündel_binär_typ_bestimmen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    knoten->datentyp = sem_bündel_ergebnis_typ(speicher, semantik, knoten->ausdruck->binär.op,
        knoten->ausdruck->binär.links, knoten->ausdruck->binär.rechts, knoten->spanne);
}

static void
sem_bündel_unär_typ_bestimmen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SEM_datentyp_t* dt = knoten->ausdruck->unär.ausdruck->datentyp;
    const char* grund = NULL;
    knoten->datentyp = dt;
    if (sem_enthält_generik_param(dt->bündel.basis, 0))
    {
        semantik->unentschieden = true;
        return;
    }
    if (knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_NEGIERUNG)
    {
        grund = dt->bündel.ist_maske ? NULL : "»¬« gibt es nur für Masken; »Nicht()« dreht die Bits der Zahlen um.";
    }
    else if (knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_MINUS)
    {
        grund = dt->bündel.ist_maske ? "Eine Maske hat kein Vorzeichen; »¬« dreht ihre Wahrheitswerte um."
            : sem_datentyp_ist_vorzeichenlos(dt->bündel.basis)
                ? "Bahnen ohne Vorzeichen lassen sich nicht negieren; '0 -% v' rechnet umbrechend." : NULL;
    }
    else
    {
        grund = "Diesen Operator gibt es für Bündel nicht; »Nicht()« dreht alle Bits um.";
    }
    if (grund != NULL)
    {
        sem_bündel_melden(speicher, semantik, knoten->spanne, grund);
        knoten->datentyp = semantik->typen.ungültig;
    }
}

// `v += w`; die Prüfung des Ziels läuft davor
static void
sem_bündel_rechenzuweisung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_knoten_t* links = knoten->anweisung->zuweisung.links;
    SYN_knoten_t* rechts = knoten->anweisung->zuweisung.rechts;
    g32 op = AST_AUSDRUCK_BINÄR_ADDITION;
    switch (knoten->anweisung->zuweisung.op->art)
    {
        case SPF_GLIED_ZUWEISUNG_MINUS:       op = AST_AUSDRUCK_BINÄR_SUBTRAKTION; break;
        case SPF_GLIED_ZUWEISUNG_STERN:       op = AST_AUSDRUCK_BINÄR_MULTIPLIKATION; break;
        case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT: op = AST_AUSDRUCK_BINÄR_DIVISION; break;
        case SPF_GLIED_ZUWEISUNG_PROZENT:     op = AST_AUSDRUCK_BINÄR_MODULO; break;
        default: break;
    }
    sem_ausdruck_analysieren(speicher, semantik, rechts, sem_ist_kompositum(rechts) ? links->datentyp : NULL);
    if (rechts->datentyp != NULL)
    {
        sem_bündel_ergebnis_typ(speicher, semantik, op, links, rechts, knoten->spanne);
    }
}

// `v[i]`: die Basis ist schon analysiert
static void
sem_bündel_index_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_knoten_t* index = knoten->ausdruck->index.index;
    SEM_datentyp_t* dt = knoten->ausdruck->index.basis->datentyp;
    sem_ausdruck_analysieren(speicher, semantik, index, semantik->typen.g64);
    knoten->datentyp = dt->bündel.basis;
    if (dt->bündel.ist_maske)
    {
        sem_bündel_melden(speicher, semantik, knoten->spanne,
            "Die Bahnen einer Maske liest »Bits()«; »Erste()« nennt die erste wahre.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (!Datentyp_Gültig(index->datentyp))
    {
        return;
    }
    if (!sem_datentyp_ist_ganzzahl(index->datentyp))
    {
        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(speicher, semantik->diagnostik, index->spanne);
        return;
    }
    g64 bahn = 0;
    if (sem_konstante_ganzzahl_auswerten(index, &bahn) && (bahn < 0 || bahn >= dt->bündel.anzahl) &&
        !sem_enthält_generik_param(dt->bündel.basis, 0))
    {
        char text[128];
        snprintf(text, sizeof(text), "Die Bahn %lld gibt es nicht, das Bündel hat die Bahnen 0 bis %lld.",
            (long long)bahn, (long long)dt->bündel.anzahl - 1);
        char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
        memcpy(kopie, text, strlen(text) + 1);
        sem_bündel_melden(speicher, semantik, index->spanne, kopie);
    }
}

// `{}` oder genau so viele Werte wie Bahnen
static w32
sem_bündel_literal_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* dt)
{
    g64 anzahl = bis_feld_anzahl(knoten->ausdruck->kompositum.eigenschaften);
    if (anzahl == 0)
    {
        return true;
    }
    if (dt->bündel.ist_maske)
    {
        sem_bündel_melden(speicher, semantik, knoten->spanne,
            "Eine Maske entsteht aus einem Vergleich; '{}' ist die Maske, in der jede Bahn unwahr ist.");
        return false;
    }
    if (anzahl == dt->bündel.anzahl || sem_enthält_generik_param(dt->bündel.basis, 0))
    {
        return true;
    }
    char text[192];
    snprintf(text, sizeof(text), "Das Bündel hat %lld Bahnen, hier stehen %lld Werte; »Alle« setzt überall denselben.",
        (long long)dt->bündel.anzahl, (long long)anzahl);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    sem_bündel_melden(speicher, semantik, knoten->spanne, kopie);
    return false;
}

// Das Muster von `Ordne` ist Teil des Befehls: N Zahlen von 0 bis N - 1, die feststehen
static void
sem_bündel_muster_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, g64 bahnen)
{
    SYN_knoten_t* muster = bis_feld_anzahl(knoten->ausdruck->aufruf.argumente) == 1
        ? sem_ohne_klammern(bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, 0)) : NULL;
    if (muster == NULL || muster->art != AST_KNOTEN_AUSDRUCK_KOMPOSITUM ||
        bis_feld_anzahl(muster->ausdruck->kompositum.eigenschaften) != bahnen)
    {
        sem_bündel_melden(speicher, semantik, muster != NULL ? muster->spanne : knoten->spanne,
            "»Ordne« braucht ein Literal mit einer Bahnnummer je Bahn, etwa '{ 3; 2; 1; 0 }'; für Stellen, die erst zur "
            "Laufzeit feststehen, gibt es »Tafel«.");
        return;
    }
    n8* stellen = speicher->Anfordern(speicher, 32);
    memset(stellen, 0, 32);
    for (g32 i = 0; i < (g32)bahnen; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(muster->ausdruck->kompositum.eigenschaften, i);
        g64 stelle = 0;
        if (!sem_konstante_ganzzahl_auswerten(e->ausdruck, &stelle) || stelle < 0 || stelle >= bahnen)
        {
            sem_bündel_melden(speicher, semantik, e->ausdruck->spanne,
                "Im Muster von »Ordne« stehen feste Nummern vorhandener Bahnen, gezählt ab 0.");
            return;
        }
        stellen[i] = (n8)stelle;
    }
    knoten->ausdruck->aufruf.bündel_muster = stellen;
}

// Die eingebaute Bündelmethode oder `Prozessor/Kann`, die `knoten` ruft, sonst SYN_EINGEBAUT_KEINE
static SYN_eingebaut_e
sem_bündel_methode(SYN_knoten_t* knoten)
{
    SEM_symbol_t* routine = knoten->ausdruck->aufruf.aufgelöste_routine;
    if (routine == NULL || routine->knoten == NULL || routine->knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        return SYN_EINGEBAUT_KEINE;
    }
    SYN_knoten_t* rumpf = routine->knoten->deklaration->routine.ausdruck;
    SYN_eingebaut_e art = rumpf != NULL && rumpf->ausdruck != NULL ? rumpf->ausdruck->routine.eingebaut : SYN_EINGEBAUT_KEINE;
    return art >= SYN_EINGEBAUT_BÜNDEL_ALLE ? art : SYN_EINGEBAUT_KEINE;
}

// Was die Signaturen in std/bündel nicht ausdrücken; läuft nach der Analyse des Aufrufs
static void
sem_bündel_aufruf_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_eingebaut_e art = sem_bündel_methode(knoten);
    if (art == SYN_EINGEBAUT_KEINE || !Datentyp_Gültig(knoten->datentyp))
    {
        return;
    }
    SYN_knoten_t* erstes = bis_feld_anzahl(knoten->ausdruck->aufruf.argumente) > 0
        ? bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, 0) : NULL;
    SEM_datentyp_t* quelle = erstes != NULL ? erstes->datentyp : NULL;
    if (art == SYN_EINGEBAUT_PROZESSOR_KANN)
    {
        // Welche Stufe gefragt ist, steht im Befehl
        SYN_knoten_t* stufe = sem_ohne_klammern(erstes);
        if (stufe == NULL || stufe->art != AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
        {
            sem_bündel_melden(speicher, semantik, stufe != NULL ? stufe->spanne : knoten->spanne,
                "»Kann« fragt nach einer festen Stufe: 'Prozessor/Kann(/Avx2)'.");
        }
        return;
    }
    if (art == SYN_EINGEBAUT_BÜNDEL_ORDNE)
    {
        if (!sem_enthält_generik_param(knoten->datentyp->bündel.basis, 0))
        {
            sem_bündel_muster_prüfen(speicher, semantik, knoten, knoten->datentyp->bündel.anzahl);
        }
        return;
    }
    if (!Datentyp_Gültig(quelle))
    {
        return;
    }
    if (art == SYN_EINGEBAUT_BÜNDEL_UMGEDEUTET && quelle->art != SPF_DATENTYP_ART_BÜNDEL &&
        !sem_enthält_generik_param(quelle, 0))
    {
        sem_bündel_melden(speicher, semantik, erstes->spanne, "»Umgedeutet« nimmt ein Bündel oder eine Maske.");
    }
    else if (art == SYN_EINGEBAUT_BÜNDEL_UMGEDEUTET && quelle->art == SPF_DATENTYP_ART_BÜNDEL &&
        !sem_enthält_generik_param(quelle->bündel.basis, 0) && !sem_enthält_generik_param(knoten->datentyp->bündel.basis, 0) &&
        quelle->größe != knoten->datentyp->größe)
    {
        sem_bündel_melden(speicher, semantik, erstes->spanne,
            "»Umgedeutet« liest dieselben Bytes: Beide Bündel sind 16 oder beide 32 Byte groß. Zwei zu 16 Byte fügt "
            "»Zusammen« aneinander, eine Hälfte liefern »UntereHälfte« und »ObereHälfte«.");
    }
    if (art == SYN_EINGEBAUT_BÜNDEL_VERENGE && quelle->art == SPF_DATENTYP_ART_BÜNDEL &&
        !sem_enthält_generik_param(quelle, 0) && !sem_enthält_generik_param(quelle->bündel.basis, 0) &&
        !sem_enthält_generik_param(knoten->datentyp->bündel.basis, 0))
    {
        SEM_datentyp_t* von = quelle->bündel.basis;
        SEM_datentyp_t* nach = knoten->datentyp->bündel.basis;
        if (von->art != nach->art || von->größe != nach->größe * 2 || quelle->größe != knoten->datentyp->größe)
        {
            sem_bündel_melden(speicher, semantik, erstes->spanne,
                "»Verenge« nimmt zwei gleich große Bündel mit doppelt so breiten Bahnen, etwa N16x8 oder G16x8 für N8x16.");
        }
    }
}
