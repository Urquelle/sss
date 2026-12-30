// Reihenfolge der globalen Variablen einer Datei in `__init` (Teil von spf/senker.c), und für `#!`: welche davon
// es braucht.
//
// `a |= b + 1. b |= 5.` setzt `b` zuerst. Wovon ein Anfangswert abhängt, steht in der fertigen IR: dort
// sind auch überladene Operatoren, Vertragsmethoden und Rümpfe aufgelöst. Gesenkt wird deshalb in der
// Reihenfolge der Datei; danach werden die Abschnitte von `__init` umgehängt, aber nur bei Bedarf.

// Wie sicher eine Abhängigkeit ist. Ein Weg über mehrere Stufen ist so sicher wie seine schwächste.
enum
{
    SENKER_ABHÄNGIG_NICHT = 0,
    SENKER_ABHÄNGIG_LOSE,     // nur die Adresse wird abgelegt, oder eine Routine wird zum Wert
    SENKER_ABHÄNGIG_BENUTZT,  // die Adresse geht an einen Aufruf, oder jemand schreibt
    SENKER_ABHÄNGIG_GELESEN,  // der Wert wird gelesen, Routinen werden direkt gerufen
};

// Verweis einer Routine oder eines Abschnitts von `__init`
typedef struct SPF_senker_verweis_t
{
    g32 id; // Global-ID oder Routine-ID
    w32 ist_routine;
    g32 art;
    w32 schreibt; // oder gibt die Adresse weiter, sodass ein anderer schreiben kann
} SPF_senker_verweis_t;

typedef struct SPF_senker_verweise_t
{
    BIS_SegmentFeld(SPF_senker_verweis_t) liste;
    w32 bekannt;
} SPF_senker_verweise_t;

typedef struct SPF_senker_kante_t
{
    g32 ziel; // Abschnitt derselben Datei
    g32 art;
} SPF_senker_kante_t;

typedef BIS_SegmentFeld(SPF_senker_kante_t) SPF_senker_kanten_t;

typedef struct SPF_senker_ordner_t
{
    SPF_senker_t* s;
    SPF_ir_routine_t* init;
    SPF_senker_verweise_t* routinen; // je Routine, erst bei Bedarf gefüllt
    g32* abschnitt_von_global;       // Abschnitt + 1 in der laufenden Datei, 0 = keiner
    g32* wert_global;                // je Wert der gelesenen Routine: Global-ID + 1, aus dessen Adresse er stammt
    n64 wert_global_platz;

    // Für die laufende Datei
    SPF_senker_abschnitt_t* abschnitte; // `anzahl` Stück, dahinter das Ende
    g32 anzahl;
    const n8* weg; // NULL oder je Abschnitt: `#!` braucht ihn nicht
    SPF_senker_kanten_t* kanten;
    g32* besucht_routine; // Stempel der letzten Suche
    g32* besucht_abschnitt;
    g32* vorher; // Suche nach dem Kreis: Routine, über die eine Routine erreicht wurde
    g32* offen;
    g32 stempel;
    n8* fertig;
    g32* folge;
    g32 folge_anzahl;
} SPF_senker_ordner_t;

static void*
senker_ordner_feld(SPF_senker_t* s, n64 anzahl, n64 größe)
{
    g64 bytes = (g64)((anzahl > 0 ? anzahl : 1) * größe);
    void* erg = s->speicher->Anfordern(s->speicher, bytes);
    memset(erg, 0, (size_t)bytes);
    return erg;
}

// Ab hier gehört, was in `__init` gesenkt wird, zu `knoten`; NULL beendet die Datei
static void
senker_abschnitt_beginnen(SPF_senker_t* s, const SPF_ir_routine_t* init, const SYN_knoten_t* knoten, g32 block)
{
    const SPF_ir_block_t* b = bis_sf_element(&init->blöcke, (n64)block);
    SPF_senker_abschnitt_t abschnitt = {
        .knoten = knoten,
        .block = block,
        .stelle = bis_sf_anzahl(&b->anweisungen),
        .neue_blöcke = (g32)bis_sf_anzahl(&init->blöcke),
        .globale = bis_sf_anzahl(&s->abschnitt_globale),
    };
    bis_sf_hinzufügen(s->speicher, &s->abschnitte, abschnitt);
}

// Parameter, die ein Verbund als Wert sind: ihre Adresse wird unmittelbar kopiert. Ein Zeiger liegt
// dagegen erst in seinem Platz.
static n64
senker_params_als_wert(SPF_ir_routine_t* r)
{
    n64 erg = 0;
    if (bis_sf_anzahl(&r->blöcke) == 0)
    {
        return erg;
    }
    SPF_ir_block_t* b = bis_sf_element(&r->blöcke, 0);
    g32 wert = SPF_IR_WERT_UNGÜLTIG;
    g64 platz = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&b->anweisungen); ++i)
    {
        SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
        if (a->op == SPF_IR_OP_PARAMETER)
        {
            wert = a->ziel;
            platz = a->ganz_wert;
        }
        else if (a->op == SPF_IR_OP_KOPIEREN && wert != SPF_IR_WERT_UNGÜLTIG && a->op2 == wert && platz < 64)
        {
            erg |= 1ULL << platz;
        }
        else if (a->op != SPF_IR_OP_ALLOKA && a->op != SPF_IR_OP_SPEICHERN)
        {
            break;
        }
    }
    return erg;
}

static void
senker_verweis_hinzufügen(
    SPF_senker_ordner_t* o, SPF_senker_verweise_t* v, g64 id, w32 ist_routine, g32 art, w32 schreibt)
{
    if (id < 0)
    {
        return;
    }
    // Dieselbe Adresse wird meist gleich wieder gebraucht: die letzten Einträge genügen
    n64 anzahl = bis_sf_anzahl(&v->liste);
    for (n64 i = anzahl; i > 0 && i + 8 > anzahl; --i)
    {
        SPF_senker_verweis_t* alt = bis_sf_element(&v->liste, i - 1);
        if (alt->id == (g32)id && alt->ist_routine == ist_routine)
        {
            alt->art = alt->art > art ? alt->art : art;
            alt->schreibt = alt->schreibt || schreibt;
            return;
        }
    }
    SPF_senker_verweis_t neu = { .id = (g32)id, .ist_routine = ist_routine, .art = art, .schreibt = schreibt };
    bis_sf_hinzufügen(o->s->speicher, &v->liste, neu);
}

static void
senker_wert_benutzt(SPF_senker_ordner_t* o, SPF_senker_verweise_t* v, g32 wert, g32 art)
{
    if (wert >= 0 && o->wert_global[wert] > 0)
    {
        senker_verweis_hinzufügen(o, v, o->wert_global[wert] - 1, false, art, art == SENKER_ABHÄNGIG_BENUTZT);
    }
}

// Über die abgelegte Adresse kann später jemand schreiben
static void
senker_adresse_weitergeben(SPF_senker_ordner_t* o, SPF_senker_verweise_t* v, g32 wert)
{
    if (wert >= 0 && o->wert_global[wert] > 0)
    {
        senker_verweis_hinzufügen(o, v, o->wert_global[wert] - 1, false, SENKER_ABHÄNGIG_LOSE, true);
    }
}

static void
senker_anweisung_verweise(
    SPF_senker_ordner_t* o, SPF_ir_routine_t* r, const SPF_ir_anweisung_t* a, SPF_senker_verweise_t* v)
{
    SPF_ir_modul_t* modul = o->s->modul;
    switch (a->op)
    {
        case SPF_IR_OP_GLOBAL_ADRESSE:
            o->wert_global[a->ziel] = (g32)a->ganz_wert + 1;
            senker_verweis_hinzufügen(o, v, a->ganz_wert, false, SENKER_ABHÄNGIG_LOSE, false);
            break;
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_KOPIE:
            if (a->op1 >= 0)
            {
                o->wert_global[a->ziel] = o->wert_global[a->op1];
            }
            break;
        case SPF_IR_OP_SPEICHERN:
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_BENUTZT);
            senker_adresse_weitergeben(o, v, a->op2); // `op2` legt höchstens die Adresse ab
            break;
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_SPEICHER_KOPIEREN:
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_BENUTZT);
            senker_wert_benutzt(o, v, a->op2, SENKER_ABHÄNGIG_GELESEN);
            break;
        case SPF_IR_OP_TEXT_VERGLEICHEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_GELESEN);
            senker_wert_benutzt(o, v, a->op2, SENKER_ABHÄNGIG_GELESEN);
            break;
        case SPF_IR_OP_ATOMAR_ADDIEREN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_BENUTZT);
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_GELESEN);
            break;
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_AUSGABE:
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_GELESEN);
            break;
        case SPF_IR_OP_AUFRUF:
        {
            senker_verweis_hinzufügen(o, v, a->ganz_wert, true, SENKER_ABHÄNGIG_GELESEN, false);
            n64 als_wert = 0;
            w32 gefragt = false;
            for (g32 k = 0; k < a->arg_anzahl; ++k)
            {
                g32 arg = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                if (arg < 0 || o->wert_global[arg] == 0)
                {
                    continue;
                }
                if (!gefragt && a->ganz_wert >= 0)
                {
                    gefragt = true;
                    als_wert = senker_params_als_wert(bis_sf_element(&modul->routinen, (n64)a->ganz_wert));
                }
                senker_wert_benutzt(o, v, arg,
                    k < 64 && (als_wert >> k & 1) != 0 ? SENKER_ABHÄNGIG_GELESEN : SENKER_ABHÄNGIG_BENUTZT);
            }
        } break;
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_RÜCKRUF_ADRESSE:
            senker_verweis_hinzufügen(o, v, a->ganz_wert, true, SENKER_ABHÄNGIG_LOSE, false);
            break;
        case SPF_IR_OP_VTABLE_ADRESSE:
            if (a->ganz_wert >= 0 && (n64)a->ganz_wert < bis_sf_anzahl(&modul->vtables))
            {
                SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, (n64)a->ganz_wert);
                for (n64 m = 0; m < bis_sf_anzahl(&vt->methoden_ids); ++m)
                {
                    senker_verweis_hinzufügen(
                        o, v, bis_sf_wert(&vt->methoden_ids, m), true, SENKER_ABHÄNGIG_LOSE, false);
                }
                for (n64 k = 0; k < bis_sf_anzahl(&vt->ober_ids); ++k)
                {
                    g32 id = bis_sf_wert(&vt->ober_ids, k);
                    SPF_ir_vtable_t* ober = id >= 0 ? bis_sf_element(&modul->vtables, (n64)id) : NULL;
                    for (n64 m = 0; ober != NULL && m < bis_sf_anzahl(&ober->methoden_ids); ++m)
                    {
                        senker_verweis_hinzufügen(
                            o, v, bis_sf_wert(&ober->methoden_ids, m), true, SENKER_ABHÄNGIG_LOSE, false);
                    }
                }
            }
            break;
        case SPF_IR_OP_RÜCKGABE:
            senker_adresse_weitergeben(o, v, a->op1);
            break;
        case SPF_IR_OP_SPRUNG:
        case SPF_IR_OP_VERZWEIGUNG:
            break;
        default:
        {
            senker_wert_benutzt(o, v, a->op1, SENKER_ABHÄNGIG_BENUTZT);
            senker_wert_benutzt(o, v, a->op2, SENKER_ABHÄNGIG_BENUTZT);
            for (g32 k = 0; k < a->arg_anzahl; ++k)
            {
                senker_wert_benutzt(o, v,
                    bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)), SENKER_ABHÄNGIG_BENUTZT);
            }
        } break;
    }
}

static void
senker_werte_vorbereiten(SPF_senker_ordner_t* o, const SPF_ir_routine_t* r)
{
    n64 werte = (n64)r->nächste_wert_id;
    if (werte > o->wert_global_platz)
    {
        o->wert_global_platz = werte * 2;
        o->wert_global = senker_ordner_feld(o->s, o->wert_global_platz, sizeof(g32));
        return;
    }
    if (werte > 0) // sonst ist das Feld vielleicht noch nicht angelegt
    {
        memset(o->wert_global, 0, (size_t)werte * sizeof(g32));
    }
}

static SPF_senker_verweise_t*
senker_routine_verweise(SPF_senker_ordner_t* o, g32 id)
{
    SPF_senker_verweise_t* erg = &o->routinen[id];
    if (erg->bekannt)
    {
        return erg;
    }
    erg->bekannt = true;
    bis_sf_init(&erg->liste);
    SPF_ir_routine_t* r = bis_sf_element(&o->s->modul->routinen, (n64)id);
    senker_werte_vorbereiten(o, r);
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            senker_anweisung_verweise(o, r, bis_sf_element(&b->anweisungen, ai), erg);
        }
    }
    // Wer über Metadaten ruft, kann jede Routine meinen, deren Adresse in einer Tabelle steht
    if (o->s->selbst_aufrufbar && id + 1 == o->s->selbst_aufrufstelle)
    {
        senker_verweis_hinzufügen(o, erg, o->s->selbst_init_id, true, SENKER_ABHÄNGIG_LOSE, false);
    }
    return erg;
}

static void
senker_kante_hinzufügen(SPF_senker_ordner_t* o, g32 von, g32 nach, g32 art)
{
    for (n64 i = 0; i < bis_sf_anzahl(&o->kanten[von]); ++i)
    {
        if (((SPF_senker_kante_t*)bis_sf_element(&o->kanten[von], i))->ziel == nach)
        {
            return; // die sichersten Wege werden zuerst gesucht
        }
    }
    SPF_senker_kante_t kante = { .ziel = nach, .art = art };
    bis_sf_hinzufügen(o->s->speicher, &o->kanten[von], kante);
}

// Alle Abschnitte, von denen `nr` über Verweise ab der Sicherheit `art` abhängt
static void
senker_kanten_suchen(SPF_senker_ordner_t* o, g32 nr, const SPF_senker_verweise_t* eigene, g32 art)
{
    ++o->stempel;
    n64 offen_anz = 0;
    const SPF_senker_verweise_t* v = eigene;
    for (;;)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&v->liste); ++i)
        {
            const SPF_senker_verweis_t* verweis = bis_sf_element(&v->liste, i);
            if (verweis->art < art)
            {
                continue;
            }
            if (!verweis->ist_routine)
            {
                g32 ziel = o->abschnitt_von_global[verweis->id] - 1;
                if (ziel >= 0)
                {
                    senker_kante_hinzufügen(o, nr, ziel, art);
                }
            }
            else if (o->besucht_routine[verweis->id] != o->stempel)
            {
                o->besucht_routine[verweis->id] = o->stempel;
                o->offen[offen_anz++] = verweis->id;
            }
        }
        if (offen_anz == 0)
        {
            return;
        }
        v = senker_routine_verweise(o, o->offen[--offen_anz]);
    }
}

// Hängt `von` über Kanten ab der Sicherheit `art` von `nach` ab?
static w32
senker_abschnitt_erreicht(SPF_senker_ordner_t* o, g32 von, g32 nach, g32 art)
{
    ++o->stempel;
    n64 offen_anz = 0;
    o->offen[offen_anz++] = von;
    o->besucht_abschnitt[von] = o->stempel;
    while (offen_anz > 0)
    {
        SPF_senker_kanten_t* kanten = &o->kanten[o->offen[--offen_anz]];
        for (n64 i = 0; i < bis_sf_anzahl(kanten); ++i)
        {
            const SPF_senker_kante_t* kante = bis_sf_element(kanten, i);
            if (kante->art < art)
            {
                continue;
            }
            if (kante->ziel == nach)
            {
                return true;
            }
            if (o->besucht_abschnitt[kante->ziel] != o->stempel)
            {
                o->besucht_abschnitt[kante->ziel] = o->stempel;
                o->offen[offen_anz++] = kante->ziel;
            }
        }
    }
    return false;
}

// Erst alles, was `nr` braucht, dann `nr`. In einem Kreis zählen nur die Kanten, die ihn nicht selbst
// schließen: `x | *T = &y.` darf vor `y` stehen, wenn `y` den Wert von `x` liest.
static void
senker_abschnitt_einreihen(SPF_senker_ordner_t* o, g32 nr)
{
    o->fertig[nr] = 1;
    for (;;)
    {
        // In der Reihenfolge der Datei, damit sich möglichst wenig verschiebt
        g32 nächster = -1;
        for (n64 i = 0; i < bis_sf_anzahl(&o->kanten[nr]); ++i)
        {
            const SPF_senker_kante_t* kante = bis_sf_element(&o->kanten[nr], i);
            if (!o->fertig[kante->ziel] && (nächster < 0 || kante->ziel < nächster) &&
                (kante->art == SENKER_ABHÄNGIG_GELESEN ||
                 !senker_abschnitt_erreicht(o, kante->ziel, nr, kante->art)))
            {
                nächster = kante->ziel;
            }
        }
        if (nächster < 0)
        {
            break;
        }
        senker_abschnitt_einreihen(o, nächster);
    }
    o->folge[o->folge_anzahl++] = nr;
}

static BIS_text_t
senker_global_name(const SPF_senker_ordner_t* o, g32 id)
{
    return ((SPF_ir_global_t*)bis_sf_element(&o->s->modul->globale, (n64)id))->name;
}

// Der erste Name; `x =; y |= F().` hält den Wert für `x` in einer versteckten Variable
static BIS_text_t
senker_abschnitt_name(const SPF_senker_ordner_t* o, g32 nr)
{
    BIS_text_t erg = {0};
    for (n64 i = o->abschnitte[nr].globale; i < o->abschnitte[nr + 1].globale; ++i)
    {
        erg = senker_global_name(o, bis_sf_wert(&o->s->abschnitt_globale, i));
        if (erg.größe > 0 && erg.daten[0] != '$')
        {
            break;
        }
    }
    return erg;
}

// Der Name im Quelltext; im IR stehen Modul und Typargumente davor und dahinter
static BIS_text_t
senker_routine_name(const SPF_senker_ordner_t* o, g32 id)
{
    for (n64 i = 0; i < bis_sf_anzahl(&o->s->modul_symbole); ++i)
    {
        const SPF_senker_symbol_eintrag_t* e = bis_sf_element(&o->s->modul_symbole, i);
        if (e->routine_id == id && e->symbol != NULL && e->symbol->name.größe > 0)
        {
            return e->symbol->name;
        }
    }
    return ((SPF_ir_routine_t*)bis_sf_element(&o->s->modul->routinen, (n64)id))->name;
}

// Der Anfangswert von `nr` liest über gerufene Routinen eine Variable des Abschnitts `ziel`: der Weg
// dorthin als »F → G → x«
static BIS_text_t
senker_weg_beschreiben(SPF_senker_ordner_t* o, const SPF_senker_verweise_t* eigene, g32 ziel, BIS_text_t bisher)
{
    ++o->stempel;
    g32 vorn = 0;
    g32 hinten = 0;
    g32 routine = SPF_IR_ROUTINE_UNGÜLTIG;
    for (;;)
    {
        const SPF_senker_verweise_t* v = routine == SPF_IR_ROUTINE_UNGÜLTIG ? eigene : senker_routine_verweise(o, routine);
        for (n64 i = 0; i < bis_sf_anzahl(&v->liste); ++i)
        {
            const SPF_senker_verweis_t* verweis = bis_sf_element(&v->liste, i);
            if (verweis->art != SENKER_ABHÄNGIG_GELESEN)
            {
                continue;
            }
            if (verweis->ist_routine)
            {
                if (o->besucht_routine[verweis->id] != o->stempel)
                {
                    o->besucht_routine[verweis->id] = o->stempel;
                    o->vorher[verweis->id] = routine;
                    o->offen[hinten++] = verweis->id;
                }
                continue;
            }
            if (o->abschnitt_von_global[verweis->id] - 1 != ziel)
            {
                continue;
            }
            BIS_text_t name = senker_global_name(o, verweis->id);
            BIS_text_t weg = spf_diagnostik_formatieren(o->s->speicher, "%.*s", (int)name.größe, name.daten);
            for (g32 r = routine; r != SPF_IR_ROUTINE_UNGÜLTIG; r = o->vorher[r])
            {
                name = senker_routine_name(o, r);
                weg = spf_diagnostik_formatieren(o->s->speicher, "%.*s → %.*s",
                    (int)name.größe, name.daten, (int)weg.größe, weg.daten);
            }
            return spf_diagnostik_formatieren(o->s->speicher, "%.*s → %.*s",
                (int)bisher.größe, bisher.daten, (int)weg.größe, weg.daten);
        }
        if (vorn == hinten)
        {
            return bisher;
        }
        routine = o->offen[vorn++];
    }
}

// `x |= L().`, und `L` liest `x`: es gibt keine Reihenfolge, in der das den fertigen Wert liefert
static void
senker_kreise_melden(SPF_senker_ordner_t* o, SPF_senker_verweise_t* eigene)
{
    n8* gemeldet = senker_ordner_feld(o->s, (n64)o->anzahl, 1);
    g32* über = senker_ordner_feld(o->s, (n64)o->anzahl, sizeof(g32));
    for (g32 nr = 0; nr < o->anzahl; ++nr)
    {
        if (gemeldet[nr] || !senker_abschnitt_erreicht(o, nr, nr, SENKER_ABHÄNGIG_GELESEN))
        {
            continue;
        }
        // Kürzester Kreis: rückwärts nach dem Abschnitt, über den jeder erreicht wurde
        ++o->stempel;
        g32 vorn = 0;
        g32 hinten = 0;
        g32 letzter = -1;
        o->offen[hinten++] = nr;
        o->besucht_abschnitt[nr] = o->stempel;
        while (letzter < 0 && vorn < hinten)
        {
            g32 von = o->offen[vorn++];
            for (n64 i = 0; i < bis_sf_anzahl(&o->kanten[von]) && letzter < 0; ++i)
            {
                const SPF_senker_kante_t* kante = bis_sf_element(&o->kanten[von], i);
                if (kante->art != SENKER_ABHÄNGIG_GELESEN)
                {
                    continue;
                }
                if (kante->ziel == nr)
                {
                    letzter = von;
                }
                else if (o->besucht_abschnitt[kante->ziel] != o->stempel)
                {
                    o->besucht_abschnitt[kante->ziel] = o->stempel;
                    über[kante->ziel] = von;
                    o->offen[hinten++] = kante->ziel;
                }
            }
        }
        // `über` umdrehen, dann den Weg vorwärts beschreiben
        g32 danach = nr;
        for (g32 k = letzter; k != nr;)
        {
            g32 davor = über[k];
            über[k] = danach;
            danach = k;
            k = davor;
        }
        über[nr] = danach;

        BIS_text_t name = senker_abschnitt_name(o, nr);
        BIS_text_t weg = name;
        g32 k = nr;
        do
        {
            gemeldet[k] = 1;
            weg = senker_weg_beschreiben(o, &eigene[k], über[k], weg);
            k = über[k];
        } while (k != nr);
        spf_diagnostik_melden_fehler_kreis(o->s->speicher, o->s->diagnostik, o->abschnitte[nr].knoten->spanne,
            spf_diagnostik_formatieren(o->s->speicher,
                "Der Anfangswert von »%.*s« hängt von sich selbst ab: %.*s. Beim Lesen hätte die Variable noch keinen Wert.",
                (int)name.größe, name.daten, (int)weg.größe, weg.daten));
    }
}

// Schneidet den Block an der Stelle ab; der Rest kommt in einen neuen
static g32
senker_init_teilen(SPF_senker_ordner_t* o, const SPF_senker_abschnitt_t* ab)
{
    g32 erg = spf_ir_block_hinzufügen(o->s->speicher, o->init, bis_text("global"))->id;
    SPF_ir_block_t* neu = bis_sf_element(&o->init->blöcke, (n64)erg);
    SPF_ir_block_t* alt = bis_sf_element(&o->init->blöcke, (n64)ab->block);
    for (n64 i = ab->stelle; i < bis_sf_anzahl(&alt->anweisungen); ++i)
    {
        bis_sf_hinzufügen(o->s->speicher, &neu->anweisungen, bis_sf_wert(&alt->anweisungen, i));
    }
    while (bis_sf_anzahl(&alt->anweisungen) > ab->stelle)
    {
        bis_sf_entfernen_ende(&alt->anweisungen);
    }
    return erg;
}

static void
senker_init_verbinden(SPF_senker_ordner_t* o, g32 von, g32 nach)
{
    SPF_ir_block_t* b = bis_sf_element(&o->init->blöcke, (n64)von);
    SPF_ir_anweisung_t* ende = bis_sf_letztes(&b->anweisungen);
    if (ende != NULL && spf_ir_op_ist_terminator(ende->op))
    {
        return; // endet immer in einer Panik
    }
    SPF_ir_anweisung_t sprung = {
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = nach,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
    };
    bis_sf_hinzufügen(o->s->speicher, &b->anweisungen, sprung);
}

static void
senker_init_leeren(SPF_senker_ordner_t* o, g32 block)
{
    SPF_ir_block_t* b = bis_sf_element(&o->init->blöcke, (n64)block);
    bis_sf_leeren(&b->anweisungen);
    SPF_ir_anweisung_t zurück = {
        .op = SPF_IR_OP_RÜCKGABE,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    bis_sf_hinzufügen(o->s->speicher, &b->anweisungen, zurück);
}

static void
senker_abschnitte_umhängen(SPF_senker_ordner_t* o)
{
    g32* anfang = senker_ordner_feld(o->s, (n64)o->anzahl + 1, sizeof(g32));
    // Von hinten, damit die Stellen davor gültig bleiben
    for (g32 i = o->anzahl; i >= 0; --i)
    {
        anfang[i] = senker_init_teilen(o, &o->abschnitte[i]);
    }
    g32 davor = o->abschnitte[0].block;
    for (g32 k = 0; k < o->folge_anzahl; ++k)
    {
        g32 nr = o->folge[k];
        senker_init_verbinden(o, davor, anfang[nr]);
        // Ohne eigene Blöcke liegt der ganze Abschnitt im neuen
        davor = o->abschnitte[nr + 1].block == o->abschnitte[nr].block ? anfang[nr] : o->abschnitte[nr + 1].block;
    }
    senker_init_verbinden(o, davor, anfang[o->anzahl]);
    // Was wegfällt, erreicht niemand mehr. Der Code darf auch nicht mehr als erreichbar gelten
    for (g32 nr = 0; nr < o->anzahl; ++nr)
    {
        if (o->weg == NULL || !o->weg[nr])
        {
            continue;
        }
        senker_init_leeren(o, anfang[nr]);
        for (g32 bi = o->abschnitte[nr].neue_blöcke; bi < o->abschnitte[nr + 1].neue_blöcke; ++bi)
        {
            senker_init_leeren(o, bi);
        }
    }
    spf_ir_cfg_neu_aufbauen(o->s->speicher, o->init);
}

static void
senker_abschnitt_lesen(
    SPF_senker_ordner_t* o, const SPF_senker_abschnitt_t* ab, const SPF_senker_abschnitt_t* danach,
    SPF_senker_verweise_t* v)
{
    // Der angefangene Block, dann die neuen; der nächste Abschnitt setzt im letzten davon fort
    g32 bi = ab->block;
    g32 weiter = ab->neue_blöcke;
    for (;;)
    {
        SPF_ir_block_t* b = bis_sf_element(&o->init->blöcke, (n64)bi);
        n64 bis = bi == danach->block ? danach->stelle : bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = bi == ab->block ? ab->stelle : 0; ai < bis; ++ai)
        {
            senker_anweisung_verweise(o, o->init, bis_sf_element(&b->anweisungen, ai), v);
        }
        if (weiter == danach->neue_blöcke)
        {
            break;
        }
        bi = weiter++;
    }
}

// Was der Abschnitt `nr` selbst braucht. Liefert falsch, wenn nichts dabei ist.
static w32
senker_abschnitt_verweise(SPF_senker_ordner_t* o, g32 nr, SPF_senker_verweise_t* v)
{
    senker_abschnitt_lesen(o, &o->abschnitte[nr], &o->abschnitte[nr + 1], v);

    // Die eigenen Variablen setzt er; liest er sie selbst, hat das schon die Semantik gemeldet
    w32 erg = false;
    for (n64 i = 0; i < bis_sf_anzahl(&v->liste); ++i)
    {
        SPF_senker_verweis_t* verweis = bis_sf_element(&v->liste, i);
        if (!verweis->ist_routine)
        {
            g32 ziel = o->abschnitt_von_global[verweis->id] - 1;
            if (ziel < 0 || ziel == nr)
            {
                verweis->art = SENKER_ABHÄNGIG_NICHT;
            }
        }
        erg = erg || verweis->art != SENKER_ABHÄNGIG_NICHT;
    }
    return erg;
}

static void
senker_datei_ordnen(SPF_senker_ordner_t* o)
{
    SPF_senker_t* s = o->s;
    SPF_senker_verweise_t* eigene = senker_ordner_feld(s, (n64)o->anzahl, sizeof(SPF_senker_verweise_t));
    o->kanten = senker_ordner_feld(s, (n64)o->anzahl, sizeof(SPF_senker_kanten_t));

    senker_werte_vorbereiten(o, o->init);
    for (g32 nr = 0; nr < o->anzahl; ++nr)
    {
        bis_sf_init(&eigene[nr].liste);
        bis_sf_init(&o->kanten[nr]);
        eigene[nr].bekannt = senker_abschnitt_verweise(o, nr, &eigene[nr]);
    }

    w32 umordnen = false;
    w32 kreis = false;
    for (g32 nr = 0; nr < o->anzahl; ++nr)
    {
        if (!eigene[nr].bekannt)
        {
            continue;
        }
        for (g32 art = SENKER_ABHÄNGIG_GELESEN; art >= SENKER_ABHÄNGIG_LOSE; --art)
        {
            senker_kanten_suchen(o, nr, &eigene[nr], art);
        }
        for (n64 i = 0; i < bis_sf_anzahl(&o->kanten[nr]); ++i)
        {
            const SPF_senker_kante_t* kante = bis_sf_element(&o->kanten[nr], i);
            umordnen = umordnen || kante->ziel > nr;
            kreis = kreis || (kante->ziel >= nr && kante->art == SENKER_ABHÄNGIG_GELESEN);
        }
    }
    // Für »#!« nicht: das Programm selbst wird noch gesenkt und meldet dann
    if (kreis && !s->nur_anfangswerte)
    {
        senker_kreise_melden(o, eigene);
    }
    w32 anders = false;
    for (g32 nr = 0; o->weg != NULL && nr < o->anzahl; ++nr)
    {
        anders = anders || o->weg[nr];
    }
    if (!umordnen && !anders)
    {
        return;
    }

    o->fertig = senker_ordner_feld(s, (n64)o->anzahl, 1);
    o->folge = senker_ordner_feld(s, (n64)o->anzahl, sizeof(g32));
    o->folge_anzahl = 0;
    for (g32 nr = 0; nr < o->anzahl; ++nr)
    {
        if (!o->fertig[nr])
        {
            senker_abschnitt_einreihen(o, nr);
        }
    }
    for (g32 nr = 0; nr < o->anzahl; ++nr)
    {
        anders = anders || o->folge[nr] != nr;
    }
    if (anders)
    {
        g32 bleiben = 0;
        for (g32 k = 0; k < o->folge_anzahl; ++k)
        {
            if (o->weg == NULL || !o->weg[o->folge[k]])
            {
                o->folge[bleiben++] = o->folge[k];
            }
        }
        o->folge_anzahl = bleiben;
        senker_abschnitte_umhängen(o);
    }
}

typedef struct SPF_senker_bedarf_t
{
    SPF_senker_ordner_t* o;
    SPF_senker_verweise_t* eigene; // je Abschnitt
    g32* von_global;               // Abschnitt + 1
    n8* abschnitte;                // je Abschnitt: gebraucht?
    n8* globale;                   // ebenso
    n8* routinen;                  // ebenso
    g32* offen_abschnitte;
    n64 offen_abschnitte_anz;
    n64 offen_routinen_anz;
    g32 eigener; // der Abschnitt, in dem das `#!` steht, sonst -1
} SPF_senker_bedarf_t;

static void
senker_bedarf_vormerken(SPF_senker_bedarf_t* b, const SPF_senker_verweise_t* v)
{
    for (n64 i = 0; i < bis_sf_anzahl(&v->liste); ++i)
    {
        const SPF_senker_verweis_t* verweis = bis_sf_element(&v->liste, i);
        if (verweis->ist_routine)
        {
            if (!b->routinen[verweis->id])
            {
                b->routinen[verweis->id] = 1;
                b->o->offen[b->offen_routinen_anz++] = verweis->id;
            }
            continue;
        }
        b->globale[verweis->id] = 1;
        g32 ziel = b->von_global[verweis->id] - 1;
        if (ziel >= 0 && ziel != b->eigener && !b->abschnitte[ziel])
        {
            b->abschnitte[ziel] = 1;
            b->offen_abschnitte[b->offen_abschnitte_anz++] = ziel;
        }
    }
}

static void
senker_bedarf_verfolgen(SPF_senker_bedarf_t* b)
{
    for (;;)
    {
        if (b->offen_routinen_anz > 0)
        {
            senker_bedarf_vormerken(b, senker_routine_verweise(b->o, b->o->offen[--b->offen_routinen_anz]));
        }
        else if (b->offen_abschnitte_anz > 0)
        {
            senker_bedarf_vormerken(b, &b->eigene[b->offen_abschnitte[--b->offen_abschnitte_anz]]);
        }
        else
        {
            return;
        }
    }
}

// Kann der Anfangswert, auch über Routinen, eine Variable verändern, die schon gebraucht wird? `ok |= FülleTafel().`
// Liest er eine Variable, in der eine Adresse liegt, zählt auch, wohin die zeigt: `p |= &tafel. ok |= FülleÜber(p).`
static w32
senker_abschnitt_schreibt_gebrauchtes(SPF_senker_bedarf_t* b, n64 nr)
{
    SPF_senker_ordner_t* o = b->o;
    ++o->stempel;
    n64 offen_anz = 0;
    n64 abschnitte_anz = 0;
    const SPF_senker_verweise_t* v = &b->eigene[nr];
    o->besucht_abschnitt[nr] = o->stempel;
    for (;;)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&v->liste); ++i)
        {
            const SPF_senker_verweis_t* verweis = bis_sf_element(&v->liste, i);
            if (!verweis->ist_routine)
            {
                if (verweis->schreibt && b->globale[verweis->id])
                {
                    return true;
                }
                g32 ziel = b->von_global[verweis->id] - 1;
                if (ziel >= 0 && o->besucht_abschnitt[ziel] != o->stempel)
                {
                    o->besucht_abschnitt[ziel] = o->stempel;
                    b->offen_abschnitte[abschnitte_anz++] = ziel;
                }
            }
            else if (o->besucht_routine[verweis->id] != o->stempel)
            {
                o->besucht_routine[verweis->id] = o->stempel;
                o->offen[offen_anz++] = verweis->id;
            }
        }
        if (offen_anz > 0)
        {
            v = senker_routine_verweise(o, o->offen[--offen_anz]);
        }
        else if (abschnitte_anz > 0)
        {
            v = &b->eigene[b->offen_abschnitte[--abschnitte_anz]];
        }
        else
        {
            return false;
        }
    }
}

// `x | G32 = #! L().`, und `L` liest `x`. Wie bei senker_kreise_melden zählt nur, was sicher gelesen wird
static w32
senker_ausführen_liest_sich(SPF_senker_bedarf_t* b, n64 gesamt)
{
    SPF_senker_ordner_t* o = b->o;
    n8* gesehen = senker_ordner_feld(o->s, gesamt, 1);
    ++o->stempel;
    n64 routinen = 0;
    n64 abschnitte = 0;
    const SPF_senker_verweise_t* v = senker_routine_verweise(o, o->s->ausführen_id);
    for (;;)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&v->liste); ++i)
        {
            const SPF_senker_verweis_t* verweis = bis_sf_element(&v->liste, i);
            if (verweis->art != SENKER_ABHÄNGIG_GELESEN)
            {
                continue;
            }
            if (verweis->ist_routine)
            {
                if (o->besucht_routine[verweis->id] != o->stempel)
                {
                    o->besucht_routine[verweis->id] = o->stempel;
                    o->offen[routinen++] = verweis->id;
                }
                continue;
            }
            g32 ziel = b->von_global[verweis->id] - 1;
            if (ziel >= 0 && ziel == b->eigener)
            {
                return true;
            }
            if (ziel >= 0 && !gesehen[ziel])
            {
                gesehen[ziel] = 1;
                b->offen_abschnitte[abschnitte++] = ziel;
            }
        }
        if (routinen > 0)
        {
            v = senker_routine_verweise(o, o->offen[--routinen]);
        }
        else if (abschnitte > 0)
        {
            v = &b->eigene[b->offen_abschnitte[--abschnitte]];
        }
        else
        {
            return false;
        }
    }
}

// Für `#!`: je Abschnitt, ob er wegfällt. Es braucht die Variablen, die sein Ausdruck benutzt, die Anfangswerte, von
// denen sie abhängen, und jeden, der sie verändert. Merkt auch, welche offenen `#!` es dabei erreicht
static n8*
senker_anfangswerte_beschränken(SPF_senker_ordner_t* o, const SPF_senker_abschnitt_t* alle, n64 gesamt)
{
    SPF_senker_t* s = o->s;
    SPF_senker_bedarf_t b = {
        .o = o,
        .eigene = senker_ordner_feld(s, gesamt + 1, sizeof(SPF_senker_verweise_t)),
        .von_global = senker_ordner_feld(s, bis_sf_anzahl(&s->modul->globale), sizeof(g32)),
        .abschnitte = senker_ordner_feld(s, gesamt, 1),
        .globale = senker_ordner_feld(s, bis_sf_anzahl(&s->modul->globale), 1),
        .routinen = senker_ordner_feld(s, bis_sf_anzahl(&s->modul->routinen), 1),
        .offen_abschnitte = senker_ordner_feld(s, gesamt, sizeof(g32)),
        .eigener = -1,
    };
    for (n64 i = 0; i < bis_sf_anzahl(&s->offene); ++i)
    {
        const SPF_senker_offen_t* offen = bis_sf_element(&s->offene, i);
        if (offen->knoten == s->ausführen && offen->abschnitt >= 0 && alle[offen->abschnitt].knoten != NULL)
        {
            b.eigener = offen->abschnitt;
        }
    }

    // Vor dem ersten Abschnitt stehen die Speicherwirte, hinter jeder Datei ihre `#umgebung`-Standardwerte: beides bleibt
    SPF_senker_abschnitt_t ende = { .block = -1, .neue_blöcke = (g32)bis_sf_anzahl(&o->init->blöcke) };
    SPF_senker_abschnitt_t anfang = { .neue_blöcke = 1 };
    senker_werte_vorbereiten(o, o->init);
    bis_sf_init(&b.eigene[gesamt].liste);
    senker_abschnitt_lesen(o, &anfang, gesamt > 0 ? &alle[0] : &ende, &b.eigene[gesamt]);
    for (n64 i = 0; i < gesamt; ++i)
    {
        bis_sf_init(&b.eigene[i].liste);
        senker_abschnitt_lesen(o, &alle[i], i + 1 < gesamt ? &alle[i + 1] : &ende, &b.eigene[i]);
        n64 globale_bis = i + 1 < gesamt ? alle[i + 1].globale : bis_sf_anzahl(&s->abschnitt_globale);
        for (n64 g = alle[i].globale; g < globale_bis; ++g)
        {
            b.von_global[bis_sf_wert(&s->abschnitt_globale, g)] = (g32)i + 1;
        }
    }

    b.routinen[s->ausführen_id] = 1;
    o->offen[b.offen_routinen_anz++] = s->ausführen_id;
    senker_bedarf_vormerken(&b, &b.eigene[gesamt]);
    for (n64 i = 0; i < gesamt; ++i)
    {
        if (alle[i].knoten == NULL)
        {
            b.abschnitte[i] = 1;
            senker_bedarf_vormerken(&b, &b.eigene[i]);
        }
    }
    senker_bedarf_verfolgen(&b);
    for (w32 mehr = true; mehr;)
    {
        mehr = false;
        for (n64 i = 0; i < gesamt; ++i)
        {
            if (!b.abschnitte[i] && (g32)i != b.eigener && senker_abschnitt_schreibt_gebrauchtes(&b, i))
            {
                mehr = true;
                b.abschnitte[i] = 1;
                senker_bedarf_vormerken(&b, &b.eigene[i]);
                senker_bedarf_verfolgen(&b);
            }
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&s->offene); ++i)
    {
        SPF_senker_offen_t* offen = bis_sf_element(&s->offene, i);
        offen->gebraucht = offen->routine_id != o->init->id ? b.routinen[offen->routine_id]
            : offen->abschnitt < 0 || b.abschnitte[offen->abschnitt];
    }
    if (b.eigener >= 0 && senker_ausführen_liest_sich(&b, gesamt))
    {
        BIS_text_t name = {0};
        for (n64 g = alle[b.eigener].globale; g < alle[b.eigener + 1].globale && name.größe == 0; ++g)
        {
            BIS_text_t n = senker_global_name(o, bis_sf_wert(&s->abschnitt_globale, g));
            name = n.größe > 0 && n.daten[0] != '$' ? n : name;
        }
        s->ausführen_kreis = name.größe > 0 ? name : bis_text("?");
    }

    for (n64 i = 0; i < gesamt; ++i)
    {
        b.abschnitte[i] = !b.abschnitte[i];
    }
    return b.abschnitte;
}

// Nach allen Rümpfen und bevor `__init` die Tabellen der Selbstwahrnehmung füllen lässt: ordnet die globalen
// Variablen jeder Datei
static void
senker_globale_ordnen(SPF_senker_t* s, SPF_ir_routine_t* init)
{
    n64 gesamt = bis_sf_anzahl(&s->abschnitte);
    n64 routinen = bis_sf_anzahl(&s->modul->routinen);
    n64 platz = (routinen > gesamt ? routinen : gesamt) + 1;
    SPF_senker_ordner_t o = {
        .s = s,
        .init = init,
        .routinen = senker_ordner_feld(s, routinen, sizeof(SPF_senker_verweise_t)),
        .abschnitt_von_global = senker_ordner_feld(s, bis_sf_anzahl(&s->modul->globale), sizeof(g32)),
        .besucht_routine = senker_ordner_feld(s, routinen, sizeof(g32)),
        .besucht_abschnitt = senker_ordner_feld(s, gesamt, sizeof(g32)),
        .vorher = senker_ordner_feld(s, routinen, sizeof(g32)),
        .offen = senker_ordner_feld(s, platz, sizeof(g32)),
    };
    SPF_senker_abschnitt_t* alle = senker_ordner_feld(s, gesamt, sizeof(SPF_senker_abschnitt_t));
    for (n64 i = 0; i < gesamt; ++i)
    {
        alle[i] = bis_sf_wert(&s->abschnitte, i);
    }

    const n8* weg = s->ausführen != NULL ? senker_anfangswerte_beschränken(&o, alle, gesamt) : NULL;

    // Die letzte Datei zuerst: Umhängen verschiebt nur, was hinter der Stelle steht
    n64 ende = gesamt;
    while (ende > 0)
    {
        n64 anfang = --ende; // auf dem Abschluss der Datei
        while (anfang > 0 && alle[anfang - 1].knoten != NULL)
        {
            --anfang;
        }
        o.abschnitte = &alle[anfang];
        o.anzahl = (g32)(ende - anfang);
        o.weg = weg != NULL ? &weg[anfang] : NULL;
        for (n64 nr = anfang; nr < ende; ++nr)
        {
            for (n64 g = alle[nr].globale; g < alle[nr + 1].globale; ++g)
            {
                o.abschnitt_von_global[bis_sf_wert(&s->abschnitt_globale, g)] = (g32)(nr - anfang) + 1;
            }
        }
        if (o.anzahl > 0)
        {
            senker_datei_ordnen(&o);
        }
        for (n64 g = alle[anfang].globale; g < alle[ende].globale; ++g)
        {
            o.abschnitt_von_global[bis_sf_wert(&s->abschnitt_globale, g)] = 0;
        }
        ende = anfang;
    }
}
