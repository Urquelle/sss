// Aufrufe in Ausdrücken: `liste/Länge()`, `Summe(korb; 1)`; eingebunden von inspektor.c.
//
// Den Aufruf übersetzt derselbe Weg wie das Programm: Die Semantik löst Überladungen auf und prägt Generisches aus,
// der Senker macht daraus eine eigene Routine, und die VM hängt sie an das laufende Programm an. Die Variablen des
// angehaltenen Aufrufs kommen als Adressen hinein. Ausgeführt wird sie über dem angehaltenen Aufrufstapel; danach
// steht das Programm wieder, wo es stand. Was der Aufruf im Speicher ändert, bleibt geändert.
//
// Fehler, Haltepunkt, Zeitgrenze und Warten auf einen anderen Faden (sie stehen alle) brechen den Aufruf ab.

#define INS_AUFRUF_NS    5000000000ULL // wenn die Vorgabe nichts anderes sagt
#define INS_AUFRUF_TAKT  1024 // so viele Befehle laufen zwischen zwei Blicken auf die Uhr
#define INS_AUFRUF_NAME  "<Ausdruck>"

// Ein übersetzter Aufruf. Bedingungen und Überwachtes kommen immer wieder
typedef struct INS_aufruf_t
{
    BIS_text_t fehler; // nicht leer: so ließ er sich nicht übersetzen
    g32 routine_id;
    SEM_datentyp_t* datentyp; // NULL: ohne Ergebnis
} INS_aufruf_t;

typedef BIS_SegmentFeld(const SPF_ir_variable_t*) INS_variablen_t;

// Sieht einem Aufruf zu. Die Sperre des Anschlusses hält der angehaltene Faden schon
typedef struct INS_wache_t
{
    SPF_inspektor_t* i;
    n64 ende_ns;
    g32 takt;
    BIS_text_t grund; // nicht leer: warum der Aufruf endet
} INS_wache_t;

// --- Zusehen ---

// Hängt an, wo der Aufruf gerade ist. Erzeugte Routinen und der Ausdruck selbst haben keine Stelle, dann gilt die
// des Aufrufers
static BIS_text_t
ins_mit_stelle(SPF_inspektor_t* i, const char* davor, BIS_text_t text, const SPF_vm_ebene_t* ebene, w32 lief_schon)
{
    char stelle[300] = "";
    for (g32 t = ebene->tiefe; t >= 0 && stelle[0] == '\0'; --t)
    {
        const SPF_vm_rahmen_t* r = &ebene->rahmen_stapel[t];
        g32 pc = (lief_schon || t < ebene->tiefe) && r->pc > 0 ? r->pc - 1 : r->pc;
        const SPF_ir_ort_t* ort = ins_ort(i, pc);
        if (ort->quelle > 0 && i->zeilen[pc] > 0 && !bis_text_ist_gleich(
                bis_sf_element(&i->prog->modul->quellen, (n64)ort->quelle - 1)->name, bis_text(INS_AUFRUF_NAME)))
        {
            BIS_text_t datei = bis_bs_pfad_dateiname(i->pfade[ort->quelle - 1]);
            snprintf(stelle, sizeof(stelle), " (%.*s:%d)", (int)datei.größe, datei.daten, i->zeilen[pc]);
        }
    }
    return ins_verbinden(i, davor, text, stelle);
}

// Würde dieser Befehl auf einen anderen Faden warten? Es stehen alle
static w32
ins_ruf_wartet(const SPF_vm_ebene_t* ebene, const SPF_vm_befehl_t* b)
{
    // `größe`: so viele Bytes der Sperre sind null, wenn sie frei ist; 0: wartet immer
    static const struct { const char* name; g32 größe; } rufe[] = {
        { "AcquireSRWLockExclusive", 8 }, { "AcquireSRWLockShared", 8 },
        { "SleepConditionVariableSRW", 0 }, { "SleepConditionVariableCS", 0 },
        { "pthread_mutex_lock", 4 }, { "pthread_rwlock_rdlock", 4 }, { "pthread_rwlock_wrlock", 4 },
        { "pthread_cond_wait", 0 }, { "pthread_cond_timedwait", 0 },
        { "pthread_cond_clockwait", 0 },
    };
    n64 basis = ebene->rahmen_stapel[ebene->tiefe].reg_basis;
    if (b->op == SPF_IR_OP_ADRESSE_WARTEN) // die Sperren in Programmen mit Fasern; mit Frist ist es Schlafen
    {
        g32 nanos = bis_sf_wert(&ebene->prog->aufruf_argumente, (n64)b->arg_start);
        g64 stand = 0;
        return ebene->reg_stapel[basis + (n64)nanos].g < 0 &&
            ins_zahl_lesen(ebene->reg_stapel[basis + (n64)b->a].n, (g32)sizeof(stand), true, &stand) &&
            (n64)stand == ebene->reg_stapel[basis + (n64)b->b].n;
    }
    if (b->op != SPF_IR_OP_AUFRUF || b->arg_anzahl < 1 || (n64)b->imm_ganz >= bis_sf_anzahl(&ebene->prog->routinen))
    {
        return false;
    }
    const SPF_vm_routine_t* ziel = bis_sf_element(&ebene->prog->routinen, (n64)b->imm_ganz);
    for (n64 n = 0; ziel->ist_fremd && n < sizeof(rufe) / sizeof(rufe[0]); ++n)
    {
        if (!bis_text_ist_gleich(ziel->fremd_symbol, bis_text((char*)rufe[n].name)))
        {
            continue;
        }
        g32 reg = bis_sf_wert(&ebene->prog->aufruf_argumente, (n64)b->arg_start);
        n64 sperre = ebene->reg_stapel[basis + (n64)reg].n;
        g64 stand = 0;
        return rufe[n].größe == 0 || (ins_zahl_lesen(sperre, rufe[n].größe, true, &stand) && stand != 0);
    }
    return false;
}

static w32
ins_wache_vor_befehl(void* kontext, SPF_vm_ebene_t* ebene)
{
    INS_wache_t* w = (INS_wache_t*)kontext;
    SPF_inspektor_t* i = w->i;
    if (w->grund.größe > 0)
    {
        return false;
    }
    if (++w->takt >= INS_AUFRUF_TAKT)
    {
        w->takt = 0;
        if (bis_bs_zeit_ns(&i->bs) > w->ende_ns)
        {
            w->grund = ins_mit_stelle(i, "Der Aufruf dauert zu lange und ist abgebrochen", (BIS_text_t){0}, ebene, false);
            return false;
        }
    }
    g32 pc = ebene->rahmen_stapel[ebene->tiefe].pc;
    if ((i->marken[pc] & INS_MARKE_HALTEPUNKT) != 0)
    {
        const INS_haltepunkt_t* h = ins_haltepunkt_suchen(i, pc);
        if (h != NULL && h->protokoll.größe <= 0)
        {
            w->grund = ins_mit_stelle(
                i, "Im Aufruf steht ein Haltepunkt, dort ist er abgebrochen", (BIS_text_t){0}, ebene, false);
            return false;
        }
    }
    const SPF_vm_befehl_t* b = bis_sf_element(&ebene->prog->befehle, (n64)pc);
    const char* grund =
        b->op == SPF_IR_OP_FADEN_STARTEN || b->op == SPF_IR_OP_FADEN_WARTEN || b->op == SPF_IR_OP_FADEN_LOSLÖSEN ||
                b->op == SPF_IR_OP_FASER_STARTEN || b->op == SPF_IR_OP_FASER_DIENST
            ? "Solange das Programm steht, laufen keine anderen Fäden; der Aufruf ist abgebrochen"
        : ins_ruf_wartet(ebene, b)
            ? "Der Aufruf müsste auf einen anderen Faden warten, und die stehen alle"
        : NULL;
    if (grund != NULL)
    {
        w->grund = ins_mit_stelle(i, grund, (BIS_text_t){0}, ebene, false);
        return false;
    }
    return true;
}

static void
ins_wache_fehler(void* kontext, SPF_vm_ebene_t* ebene, BIS_text_t text)
{
    INS_wache_t* w = (INS_wache_t*)kontext;
    if (w->grund.größe <= 0)
    {
        w->grund = ins_mit_stelle(w->i, "Laufzeitfehler im Aufruf: ", text, ebene, true);
    }
}

static void
ins_wache_ebene(void* kontext, SPF_vm_ebene_t* ebene)
{
    (void)kontext;
    (void)ebene;
}

static w32
ins_routine_rufen(
    INS_rechner_t* c, g32 routine_id, const n64* argumente, g32 anzahl, n64 ergebnis_bytes, SPF_backend_ergebnis_t* erg)
{
    SPF_inspektor_t* i = c->i;
    n64 dauer_ns = i->vorgabe->aufruf_ns > 0 ? i->vorgabe->aufruf_ns : INS_AUFRUF_NS;
    INS_wache_t wache = { .i = i, .ende_ns = bis_bs_zeit_ns(&i->bs) + dauer_ns };
    SPF_vm_inspektion_t zuschauer = {
        .kontext = &wache, .Betreten = ins_wache_ebene, .Verlassen = ins_wache_ebene,
        .VorBefehl = ins_wache_vor_befehl, .Fehler = ins_wache_fehler, .verschachtelt = true,
    };
    SPF_vm_ruf_t ruf = {
        .routine_id = routine_id,
        .argumente = argumente,
        .argument_anzahl = anzahl,
        .umgebung_adr = ins_rahmen_suchen(i, c->rahmen)->rahmen->umgebung_adr,
        .ergebnis_bytes = ergebnis_bytes,
        .zuschauer = &zuschauer,
        .fremd = i->einstellungen.fremd,
    };
    w32 steht = i->phase == INS_PHASE_STEHT; // sonst rechnet das eine Bedingung aus, während das Programm läuft
    if (steht)
    {
        ins_lauf_melden(i, SPF_INSPEKTOR_RUFT);
    }
    *erg = spf_vm_ebene_rufen(&i->stand, i->ebene, &ruf);
    if (steht)
    {
        ins_lauf_melden(i, SPF_INSPEKTOR_STEHT);
    }
    if (wache.grund.größe > 0)
    {
        return ins_scheitern(c, "", wache.grund, "");
    }
    return erg->erfolgreich || ins_scheitern(c, "", erg->fehler_text, "");
}

// --- Übersetzen ---

static w32
ins_ist_wortzeichen(char z)
{
    return (z >= 'a' && z <= 'z') || (z >= 'A' && z <= 'Z') || (z >= '0' && z <= '9') || z == '_' || ((n8)z & 0x80) != 0;
}

// Steht `name` als eigenes Wort im Text? Hinter `/` ist es ein Feld oder eine Methode
static w32
ins_name_kommt_vor(BIS_text_t text, BIS_text_t name)
{
    for (g64 n = 0; n + name.größe <= text.größe; ++n)
    {
        if (memcmp(text.daten + n, name.daten, (size_t)name.größe) != 0 ||
            (n + name.größe < text.größe && ins_ist_wortzeichen(text.daten[n + name.größe])))
        {
            continue;
        }
        g64 davor = n - 1;
        if (davor >= 0 && ins_ist_wortzeichen(text.daten[davor]))
        {
            continue;
        }
        while (davor >= 0 && (text.daten[davor] == ' ' || text.daten[davor] == '\t'))
        {
            davor -= 1;
        }
        if (davor < 0 || text.daten[davor] != '/')
        {
            return true;
        }
    }
    return false;
}

// Der Namensraum, in dem die Routine dieses Rahmens steht: ihre Datei, bei Ausprägungen mit den Typparametern
static SEM_zone_t*
ins_zone(const SPF_inspektor_t* i, const INS_rahmen_t* r)
{
    const SPF_senker_t* senker = i->bau.senker;
    for (n64 n = 0; n < bis_sf_anzahl(&senker->modul_symbole); ++n)
    {
        const SPF_senker_symbol_eintrag_t* e = bis_sf_element(&senker->modul_symbole, n);
        if (e->routine_id == r->rahmen->routine_id && e->symbol != NULL && e->symbol->zone != NULL &&
            e->symbol->zone->über != NULL)
        {
            return e->symbol->zone->über;
        }
    }
    const SPF_ir_ort_t* ort = ins_ort(i, r->pc);
    for (n64 n = 0; ort->quelle > 0 && i->schöpfer.module != NULL && n < bis_sf_anzahl(&i->schöpfer.module->module); ++n)
    {
        const SPF_modul_t* m = bis_sf_element(&i->schöpfer.module->module, n);
        if (m->zone != NULL &&
            bis_text_ist_gleich(m->zone->name, bis_sf_element(&i->prog->modul->quellen, (n64)ort->quelle - 1)->name))
        {
            return m->zone;
        }
    }
    return senker->semantik->global;
}

// Nach einem Fehler: Ausprägungen, die dabei entstanden sind, gelten nicht. Der nächste Aufruf legt sie neu an
static void
ins_ausprägungen_verwerfen(SPF_inspektor_t* i, SEM_t* semantik, n64 routinen, n64 impls)
{
    for (n64 n = routinen; n < bis_sf_anzahl(&semantik->monomorph_routinen); ++n)
    {
        SEM_monomorph_routine_t* m = bis_sf_element(&semantik->monomorph_routinen, n);
        m->verworfen = true;
        bis_tabelle_setzen(&i->dauer, semantik->monomorph_routinen_cache, m->cache_schlüssel, NULL);
    }
    for (n64 n = impls; n < bis_sf_anzahl(&semantik->impls); ++n)
    {
        SEM_impl_eintrag_t* impl = bis_sf_element(&semantik->impls, n);
        impl->verworfen = true;
        BIS_tabelle_t* cache = semantik->monomorph_impl_cache;
        for (g32 k = 0; k < cache->kapazität && cache->einträge != NULL; ++k)
        {
            if (cache->einträge[k].belegt && cache->einträge[k].wert == impl)
            {
                cache->einträge[k].wert = NULL;
            }
        }
    }
}

// Prüft den Aufruf in der Umgebung des Rahmens; NULL mit Fehlertext, wenn er dort nicht gilt
static SYN_knoten_t*
ins_aufruf_prüfen(
    SPF_inspektor_t* i, const INS_rahmen_t* r, BIS_text_t text, const INS_variablen_t* variablen,
    SEM_symbol_t** symbole, BIS_text_t* fehler)
{
    SYN_knoten_t* knoten = ins_ausdruck_einlesen(&i->schöpfer, &i->dauer, text, fehler);
    if (knoten == NULL)
    {
        return NULL;
    }
    SEM_t* semantik = i->bau.senker->semantik;
    SEM_zone_t* vorher_zone = semantik->zone;
    SPF_diagnostik_t* vorher_diagnostik = semantik->diagnostik;
    n64 routinen = bis_sf_anzahl(&semantik->monomorph_routinen);
    n64 impls = bis_sf_anzahl(&semantik->impls);

    SEM_zone_t* zone = spf_sem_zone(&i->dauer, bis_text(INS_AUFRUF_NAME), ins_zone(i, r));
    zone->ist_routine = true;
    semantik->diagnostik = spf_diagnostik(&i->dauer);
    for (n64 n = 0; n < bis_sf_anzahl(variablen); ++n)
    {
        const SPF_ir_variable_t* v = bis_sf_wert(variablen, n);
        SEM_symbol_t symbol = sem_symbol_datentyp(
            &i->dauer, knoten->spanne, SYM_VARIABLE, SYM_BEHANDELT, v->name, v->datentyp);
        symbole[n] = sem_registrieren_symbol(&i->dauer, semantik, zone, v->name, &symbol);
    }
    semantik->zone = zone;
    sem_ausdruck_analysieren(&i->dauer, semantik, knoten, NULL);
    if (semantik->impl_ausstehend > 0)
    {
        sem_impl_ausstehende_analysieren(&i->dauer, semantik);
    }
    sem_alle_impls_analysieren(&i->dauer, semantik);
    w32 gut = !spf_diagnostik_hat_fehler(*semantik->diagnostik) && Datentyp_Gültig(knoten->datentyp);
    if (!gut)
    {
        *fehler = ins_erste_meldung(*semantik->diagnostik);
        *fehler = fehler->größe > 0 ? *fehler : bis_text("Diesen Aufruf versteht der Inspektor nicht");
        ins_ausprägungen_verwerfen(i, semantik, routinen, impls);
    }
    semantik->zone = vorher_zone;
    semantik->diagnostik = vorher_diagnostik;
    return gut ? knoten : NULL;
}

static w32
ins_aufruf_übersetzen(
    INS_rechner_t* c, const INS_rahmen_t* r, BIS_text_t text, const INS_variablen_t* variablen, INS_aufruf_t* a)
{
    SPF_inspektor_t* i = c->i;
    SPF_senker_t* senker = i->bau.senker;
    SEM_symbol_t** symbole = (SEM_symbol_t**)i->kurz.Anfordern(
        &i->kurz, ((g64)bis_sf_anzahl(variablen) + 1) * (g64)sizeof(SEM_symbol_t*));
    SYN_knoten_t* knoten = ins_aufruf_prüfen(i, r, text, variablen, symbole, &a->fehler);
    if (knoten == NULL)
    {
        return false;
    }

    SPF_diagnostik_t* vorher_diagnostik = senker->diagnostik;
    senker->diagnostik = spf_diagnostik(&i->dauer);
    g32 vorher_id = SPF_IR_ROUTINE_UNGÜLTIG;
    const SPF_ir_routine_t* routine = spf_senker_ausdruck_nachreichen(
        senker, bis_text(INS_AUFRUF_NAME), knoten, symbole, (g32)bis_sf_anzahl(variablen), &vorher_id);
    BIS_text_t meldung = ins_erste_meldung(*senker->diagnostik);
    senker->diagnostik = vorher_diagnostik;

    SPF_diagnostik_t* diagnostik = spf_diagnostik(&i->dauer);
    if (!spf_vm_nachreichen(&i->dauer, i->ebene, diagnostik, &a->fehler))
    {
        i->aufrufe_gesperrt = a->fehler;
        return false;
    }
    ins_befehle_vermessen(i);
    for (n64 n = 0; n < bis_sf_anzahl(&i->haltepunkte); ++n)
    {
        ins_haltepunkt_marken_setzen(i, bis_sf_element(&i->haltepunkte, n));
    }
    if (routine == NULL)
    {
        a->fehler = meldung.größe > 0 ? meldung : bis_text("Dieser Aufruf lässt sich nicht übersetzen");
        return false;
    }
    a->routine_id = routine->id;
    a->datentyp = senker_ist_größenlos(knoten->datentyp) ? NULL : sem_datentyp_voll(knoten->datentyp);

    SPF_backend_ergebnis_t lauf;
    if (vorher_id != SPF_IR_ROUTINE_UNGÜLTIG && !ins_routine_rufen(c, vorher_id, NULL, 0, 0, &lauf))
    {
        a->fehler = ins_text_kopieren(&i->dauer, c->fehler);
        return false;
    }
    return true;
}

// --- Auswerten ---

static w32
ins_aufruf_auswerten(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg)
{
    SPF_inspektor_t* i = c->i;
    const INS_rahmen_t* r = ins_rahmen_suchen(i, c->rahmen);
    BIS_text_t quelle = spf_stelle_text(&k->spanne.von);
    BIS_text_t text = { .daten = quelle.daten + k->spanne.von.versatz,
        .größe = k->spanne.bis.versatz - k->spanne.von.versatz };
    c->mit_aufruf = true;
    if (i->ohne_aufrufe)
    {
        return ins_scheitern(c, "Beim Zeigen mit der Maus ruft der Inspektor keine Routinen", (BIS_text_t){0}, "");
    }
    if (i->im_warten)
    {
        // Sein Faden kann jeden Augenblick aus C zurückkommen und benutzt dann denselben Stapel
        return ins_scheitern(c, "Der Faden wartet gerade; Aufrufe gehen erst, wenn er weiterläuft", (BIS_text_t){0}, "");
    }
    if (i->aufrufe_gesperrt.größe > 0)
    {
        return ins_scheitern(c, "", i->aufrufe_gesperrt, "");
    }

    // Die Variablen darin; mit der Routine zusammen ist das der Schlüssel, unter dem der Aufruf übersetzt ist
    const SPF_ir_routine_t* routine = ins_ir_routine(i, r);
    INS_variablen_t variablen;
    bis_sf_init(&variablen);
    BIS_text_t ohne_speicher = {0};
    BIS_json_schreiber_t schreiber;
    bis_json_schreiber_init(&schreiber, i->bs);
    ins_format(&schreiber, "%d", r->rahmen->routine_id);
    for (n64 n = 0; n < bis_sf_anzahl(&routine->variablen); ++n)
    {
        const SPF_ir_variable_t* v = bis_sf_element(&routine->variablen, n);
        if (v->datentyp == NULL || !ins_name_kommt_vor(text, v->name) || !ins_variable_gilt(i, r, v) ||
            ins_variable_suchen(i, r, v->name) != v)
        {
            continue;
        }
        if (ins_variable_adresse(r, v) == 0)
        {
            ohne_speicher = v->name;
            continue;
        }
        bis_sf_hinzufügen(&i->kurz, &variablen, v);
        ins_format(&schreiber, ",%lld", (long long)n);
    }
    bis_json_schreiber_zeichen(&schreiber, ' ');
    bis_json_schreiber_roh(&schreiber, text.daten, text.größe);
    BIS_text_t schlüssel = ins_text_kopieren(&i->kurz, bis_json_schreiber_text(&schreiber));
    bis_json_schreiber_zerstören(&schreiber);

    if (i->aufrufe == NULL)
    {
        i->aufrufe = bis_tabelle_erstellen(&i->dauer);
        bis_tabelle_init(&i->dauer, i->aufrufe, 32);
    }
    INS_aufruf_t* a = bis_tabelle_suchen(i->aufrufe, schlüssel);
    if (a == NULL)
    {
        a = (INS_aufruf_t*)i->dauer.Anfordern(&i->dauer, (g64)sizeof(INS_aufruf_t));
        *a = (INS_aufruf_t){0};
        bis_tabelle_setzen(&i->dauer, i->aufrufe, ins_text_kopieren(&i->dauer, schlüssel), a);
        ins_aufruf_übersetzen(c, r, ins_text_kopieren(&i->dauer, text), &variablen, a);
    }
    if (a->fehler.größe > 0)
    {
        return ohne_speicher.größe > 0
            ? ins_scheitern(c, "»", ohne_speicher, "« hat hier noch keinen Speicher")
            : ins_scheitern(c, "", a->fehler, "");
    }

    g32 anzahl = (g32)bis_sf_anzahl(&variablen);
    n64* adressen = (n64*)i->kurz.Anfordern(&i->kurz, ((g64)anzahl + 1) * (g64)sizeof(n64));
    for (g32 n = 0; n < anzahl; ++n)
    {
        adressen[n] = ins_variable_adresse(r, bis_sf_wert(&variablen, (n64)n));
    }
    SPF_backend_ergebnis_t lauf;
    if (!ins_routine_rufen(c, a->routine_id, adressen, anzahl, a->datentyp != NULL ? (n64)a->datentyp->größe : 0, &lauf))
    {
        return false;
    }
    *erg = a->datentyp == NULL
        ? (INS_wert_t){ .art = INS_WERT_NICHTS }
        : (INS_wert_t){ .art = INS_WERT_STELLE, .datentyp = a->datentyp, .flüchtig = true,
              .adresse = (n64)(uintptr_t)lauf.ergebnis_speicher };
    return true;
}
