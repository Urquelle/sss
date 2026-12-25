// Ausdrücke am angehaltenen Programm: Variablen, Felder, `[i]`, `*z`, `&x`, Rechnen und Vergleichen; eingebunden von
// inspektor.c. Das alles liest nur; Aufrufe von Routinen führt das Programm aus (inspektor_aufruf.c).

typedef struct INS_rechner_t
{
    SPF_inspektor_t* i;
    g32 rahmen;
    BIS_text_t fehler;
    w32 mit_aufruf; // der Ausdruck hat eine Routine gerufen
} INS_rechner_t;

static w32 ins_rechnen(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg);
static w32 ins_aufruf_auswerten(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg);

static BIS_text_t
ins_verbinden(SPF_inspektor_t* i, const char* davor, BIS_text_t mitte, const char* danach)
{
    g64 größe = mitte.größe + (g64)(strlen(davor) + strlen(danach));
    char* daten = (char*)i->kurz.Anfordern(&i->kurz, größe + 1);
    snprintf(daten, (size_t)größe + 1, "%s%.*s%s", davor, (int)mitte.größe, mitte.daten != NULL ? mitte.daten : "", danach);
    return (BIS_text_t){ .daten = daten, .größe = größe, .länge = 0 };
}

static w32
ins_scheitern(INS_rechner_t* c, const char* davor, BIS_text_t mitte, const char* danach)
{
    if (c->fehler.größe <= 0)
    {
        c->fehler = ins_verbinden(c->i, davor, mitte, danach);
    }
    return false;
}

static void
ins_rechenwert_schreiben(BIS_json_schreiber_t* z, const INS_wert_t* w)
{
    switch (w->art)
    {
        case INS_WERT_GANZ:    ins_format(z, w->vorzeichenlos ? "%llu" : "%lld", (unsigned long long)w->ganz); break;
        case INS_WERT_DEZIMAL: ins_dezimal_schreiben(z, w->dezimal, false); break;
        case INS_WERT_BOOL:    bis_json_schreiber_cstr(z, w->ganz != 0 ? "wahr" : "unwahr"); break;
        case INS_WERT_TEXT:
        {
            g64 n = w->text.größe < INS_TEXT_GRENZE ? w->text.größe : INS_TEXT_GRENZE;
            ins_text_schreiben(z, w->text.daten, n, w->text.größe);
        } break;
        case INS_WERT_ZEIGER:  ins_format(z, "0x%llx", (unsigned long long)w->adresse); break;
        case INS_WERT_NICHTS:  bis_json_schreiber_cstr(z, "nichts"); break;
        case INS_WERT_STELLE:  break; // schreibt ins_wert_felder_schreiben
    }
}

// Macht aus einer Stelle im Speicher eine Zahl, einen Text usw.; Zusammengesetztes bleibt eine Stelle
static w32
ins_laden(INS_rechner_t* c, INS_wert_t* w)
{
    if (w->art != INS_WERT_STELLE)
    {
        return true;
    }
    SEM_datentyp_t* dt = sem_datentyp_voll(w->datentyp);
    n64 roh[2] = {0};
    if (dt == NULL || ins_ist_dyn(dt))
    {
        return true;
    }
    w32 lesbar = true;
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
            if (dt->größe > 8)
            {
                return ins_scheitern(c, "Mit 128-Bit-Zahlen rechnet der Inspektor nicht", (BIS_text_t){0}, "");
            }
            w->vorzeichenlos = sem_datentyp_ist_vorzeichenlos(dt);
            lesbar = ins_zahl_lesen(w->adresse, dt->größe, w->vorzeichenlos, &w->ganz);
            w->art = INS_WERT_GANZ;
            break;
        case SPF_DATENTYP_ART_BOOL:
            lesbar = ins_zahl_lesen(w->adresse, 1, true, &w->ganz);
            w->art = INS_WERT_BOOL;
            break;
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            lesbar = ins_lesen(w->adresse, roh, dt->größe);
            if (dt->größe == 4)
            {
                d32 kurz = 0;
                memcpy(&kurz, roh, sizeof(kurz));
                w->dezimal = (d64)kurz;
            }
            else
            {
                memcpy(&w->dezimal, roh, sizeof(w->dezimal));
            }
            w->art = INS_WERT_DEZIMAL;
            break;
        case SPF_DATENTYP_ART_ZEIGER:
            lesbar = ins_lesen(w->adresse, roh, 8);
            w->adresse = roh[0];
            w->datentyp = dt->zeiger.basis;
            w->art = INS_WERT_ZEIGER;
            w->flüchtig = false;
            break;
        case SPF_DATENTYP_ART_TEXT:
        {
            lesbar = ins_lesen(w->adresse, roh, 16) && (g64)roh[1] >= 0 && roh[1] <= (16u << 20);
            if (lesbar)
            {
                char* daten = (char*)c->i->kurz.Anfordern(&c->i->kurz, (g64)roh[1] + 1);
                daten[roh[1]] = '\0';
                lesbar = roh[1] == 0 || ins_lesen(roh[0], daten, (g64)roh[1]);
                w->text = (BIS_text_t){ .daten = daten, .größe = (g64)roh[1], .länge = 0 };
            }
            w->art = INS_WERT_TEXT;
        } break;
        default:
            break;
    }
    return lesbar || ins_scheitern(c, "Dieser Wert ist nicht lesbar", (BIS_text_t){0}, "");
}

static w32
ins_als_bool(INS_wert_t* w, BIS_text_t* fehler)
{
    if (w->art == INS_WERT_STELLE && w->datentyp != NULL && w->datentyp->art == SPF_DATENTYP_ART_BOOL)
    {
        w->art = ins_zahl_lesen(w->adresse, 1, true, &w->ganz) ? INS_WERT_BOOL : w->art;
    }
    if (w->art != INS_WERT_BOOL)
    {
        *fehler = bis_text("Das ist kein Wahrheitswert");
        return false;
    }
    return true;
}

// Folgt Zeigern bis zu dem Wert, dessen Felder oder Elemente gemeint sind
static w32
ins_ziel_verfolgen(INS_rechner_t* c, INS_wert_t* w)
{
    for (g32 n = 0; n < 8; ++n)
    {
        SEM_datentyp_t* dt = sem_datentyp_voll(w->datentyp);
        if (w->art == INS_WERT_ZEIGER)
        {
            w->art = INS_WERT_STELLE;
        }
        else if (w->art != INS_WERT_STELLE || dt == NULL)
        {
            return ins_scheitern(c, "Dieser Wert hat keine Felder", (BIS_text_t){0}, "");
        }
        else if (ins_ist_dyn(dt))
        {
            n64 paar[2] = {0};
            w->datentyp = ins_lesen(w->adresse, paar, 16) ? ins_dyn_typ(c->i->ebene, paar[1]) : NULL;
            w->adresse = paar[0];
            w->flüchtig = false;
            if (w->datentyp == NULL)
            {
                return ins_scheitern(c, "Welcher Typ hinter `*dyn` steckt, ist unbekannt", (BIS_text_t){0}, "");
            }
        }
        else if (dt->art == SPF_DATENTYP_ART_ZEIGER && !dt->zeiger.ist_mehrfach)
        {
            if (!ins_laden(c, w))
            {
                return false;
            }
            if (w->adresse == 0)
            {
                return ins_scheitern(c, "Der Zeiger ist leer", (BIS_text_t){0}, "");
            }
        }
        else
        {
            w->datentyp = dt;
            return true;
        }
    }
    return ins_scheitern(c, "Zu viele Zeiger hintereinander", (BIS_text_t){0}, "");
}

static w32
ins_name_auflösen(INS_rechner_t* c, BIS_text_t name, INS_wert_t* erg)
{
    const INS_rahmen_t* r = ins_rahmen_suchen(c->i, c->rahmen);
    if (bis_text_ist_gleich(name, bis_text("wahr")) || bis_text_ist_gleich(name, bis_text("unwahr")))
    {
        *erg = (INS_wert_t){ .art = INS_WERT_BOOL, .ganz = name.daten[0] == 'w' };
        return true;
    }
    const SPF_ir_variable_t* v = ins_variable_suchen(c->i, r, name);
    if (v != NULL)
    {
        n64 adresse = ins_variable_adresse(r, v);
        *erg = (INS_wert_t){ .art = INS_WERT_STELLE, .datentyp = sem_datentyp_voll(v->datentyp), .adresse = adresse };
        return adresse != 0 || ins_scheitern(c, "»", name, "« hat hier noch keinen Speicher");
    }
    for (n64 n = 0; n < bis_sf_anzahl(&c->i->prog->modul->globale); ++n)
    {
        const SPF_ir_global_t* g = bis_sf_element(&c->i->prog->modul->globale, n);
        if (g->datentyp != NULL && bis_text_ist_gleich(ins_routine_name(g->name), name))
        {
            *erg = (INS_wert_t){ .art = INS_WERT_STELLE, .datentyp = sem_datentyp_voll(g->datentyp),
                .adresse = ins_globale_adresse(r, n) };
            return true;
        }
    }
    return ins_scheitern(c, "»", name, "« gibt es hier nicht");
}

static w32
ins_feld_auswerten(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg)
{
    const SYN_knoten_t* feld = k->ausdruck->eigenschaft.eigenschaft;
    if (feld == NULL || feld->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return ins_scheitern(c, "Hinter `/` fehlt der Name eines Feldes", (BIS_text_t){0}, "");
    }
    BIS_text_t name = feld->ausdruck->bezeichner.wert;
    if (!ins_rechnen(c, k->ausdruck->eigenschaft.basis, erg) || !ins_ziel_verfolgen(c, erg))
    {
        return false;
    }
    SEM_datentyp_t* dt = erg->datentyp;
    w32 sicht = dt->art == SPF_DATENTYP_ART_TEXT || (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl < 0);
    if ((sicht || dt->art == SPF_DATENTYP_ART_FELD) && bis_text_ist_gleich(name, bis_text("länge")))
    {
        g64 länge = dt->art == SPF_DATENTYP_ART_FELD ? dt->feld.anzahl : -1;
        w32 lesbar = !sicht || ins_zahl_lesen(erg->adresse + 8, 8, true, &länge);
        *erg = (INS_wert_t){ .art = INS_WERT_GANZ, .ganz = länge, .vorzeichenlos = true };
        return lesbar || ins_scheitern(c, "Dieser Wert ist nicht lesbar", (BIS_text_t){0}, "");
    }
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        for (g32 n = 0; n < bis_feld_anzahl(dt->schablone.eigenschaften); ++n)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, n);
            if (bis_text_ist_gleich(e->name, name))
            {
                erg->adresse += (n64)e->versatz;
                erg->datentyp = sem_datentyp_voll(e->datentyp);
                return true;
            }
        }
        // Felder einer mit `mit` eingebetteten Schablone gelten wie eigene
        for (g32 n = 0; n < bis_feld_anzahl(dt->schablone.eigenschaften); ++n)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, n);
            SEM_datentyp_t* innen = e->ist_eingebettet ? sem_datentyp_voll(e->datentyp) : NULL;
            for (g32 m = 0; innen != NULL && innen->art == SPF_DATENTYP_ART_SCHABLONE &&
                m < bis_feld_anzahl(innen->schablone.eigenschaften); ++m)
            {
                SEM_datentyp_schablone_eigenschaft_t* tiefer = bis_feld_zgr_element(innen->schablone.eigenschaften, m);
                if (bis_text_ist_gleich(tiefer->name, name))
                {
                    erg->adresse += (n64)(e->versatz + tiefer->versatz);
                    erg->datentyp = sem_datentyp_voll(tiefer->datentyp);
                    return true;
                }
            }
        }
    }
    return ins_scheitern(c, "Ein Feld »", name, "« gibt es dort nicht");
}

static w32
ins_gleich(INS_rechner_t* c, INS_wert_t a, INS_wert_t b, w32* erg)
{
    if (!ins_laden(c, &a) || !ins_laden(c, &b))
    {
        return false;
    }
    if (a.art == INS_WERT_TEXT && b.art == INS_WERT_TEXT)
    {
        *erg = a.text.größe == b.text.größe && memcmp(a.text.daten, b.text.daten, (size_t)a.text.größe) == 0;
    }
    else if (a.art == INS_WERT_ZEIGER && b.art == INS_WERT_ZEIGER)
    {
        *erg = a.adresse == b.adresse;
    }
    else if (a.art == INS_WERT_BOOL && b.art == INS_WERT_BOOL)
    {
        *erg = (a.ganz != 0) == (b.ganz != 0);
    }
    else if (a.art == INS_WERT_GANZ && b.art == INS_WERT_GANZ)
    {
        *erg = a.ganz == b.ganz && (a.vorzeichenlos == b.vorzeichenlos || a.ganz >= 0);
    }
    else if ((a.art == INS_WERT_GANZ || a.art == INS_WERT_DEZIMAL) && (b.art == INS_WERT_GANZ || b.art == INS_WERT_DEZIMAL))
    {
        *erg = (a.art == INS_WERT_GANZ ? (d64)a.ganz : a.dezimal) == (b.art == INS_WERT_GANZ ? (d64)b.ganz : b.dezimal);
    }
    else
    {
        return ins_scheitern(c, "Diese Werte lassen sich nicht vergleichen", (BIS_text_t){0}, "");
    }
    return true;
}

static w32
ins_index_auswerten(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg)
{
    INS_wert_t index;
    if (!ins_rechnen(c, k->ausdruck->index.basis, erg) || !ins_ziel_verfolgen(c, erg) ||
        !ins_rechnen(c, k->ausdruck->index.index, &index) || !ins_laden(c, &index))
    {
        return false;
    }
    SEM_datentyp_t* dt = erg->datentyp;
    INS_sammlung_t s = ins_sammlung(dt, erg->adresse);
    if (s.art == INS_SAMMLUNG_TABELLE)
    {
        SEM_datentyp_schablone_eigenschaft_t* schlüssel = ins_feld_suchen(s.element, "schlüssel");
        SEM_datentyp_schablone_eigenschaft_t* wert = ins_feld_suchen(s.element, "wert");
        for (g64 p = ins_tabelle_nächster(&s, 0); p >= 0 && schlüssel != NULL && wert != NULL;
            p = ins_tabelle_nächster(&s, p + 1))
        {
            n64 basis = s.daten + (n64)(p * s.element->größe);
            INS_wert_t dieser = { .art = INS_WERT_STELLE, .datentyp = sem_datentyp_voll(schlüssel->datentyp),
                .adresse = basis + (n64)schlüssel->versatz };
            w32 gleich = false;
            if (!ins_gleich(c, dieser, index, &gleich))
            {
                return false;
            }
            if (gleich)
            {
                erg->datentyp = sem_datentyp_voll(wert->datentyp);
                erg->adresse = basis + (n64)wert->versatz;
                erg->flüchtig = false;
                return true;
            }
        }
        return ins_scheitern(c, "Diesen Schlüssel gibt es nicht", (BIS_text_t){0}, "");
    }
    if (index.art != INS_WERT_GANZ)
    {
        return ins_scheitern(c, "Der Index muss eine ganze Zahl sein", (BIS_text_t){0}, "");
    }

    g64 länge = ins_elemente_anzahl(dt, erg->adresse);
    n64 daten = erg->adresse;
    SEM_datentyp_t* element = NULL;
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        element = sem_datentyp_voll(dt->feld.basis);
        if (dt->feld.anzahl < 0 && !ins_lesen(erg->adresse, &daten, 8))
        {
            return ins_scheitern(c, "Dieser Wert ist nicht lesbar", (BIS_text_t){0}, "");
        }
    }
    else if (dt->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        element = sem_datentyp_voll(dt->bündel.basis);
        länge = dt->bündel.anzahl;
    }
    else if (dt->art == SPF_DATENTYP_ART_ZEIGER && dt->zeiger.ist_mehrfach)
    {
        element = sem_datentyp_voll(dt->zeiger.basis);
        länge = index.ganz + 1; // ohne bekannte Länge
        if (!ins_lesen(erg->adresse, &daten, 8))
        {
            return ins_scheitern(c, "Dieser Wert ist nicht lesbar", (BIS_text_t){0}, "");
        }
    }
    else if (s.art == INS_SAMMLUNG_LISTE || s.art == INS_SAMMLUNG_RING)
    {
        element = s.element;
        daten = s.daten;
    }
    if (element == NULL)
    {
        return ins_scheitern(c, "Dieser Wert hat keine Elemente", (BIS_text_t){0}, "");
    }
    if (index.ganz < 0 || index.ganz >= länge)
    {
        return ins_scheitern(c, "Der Index liegt außerhalb", (BIS_text_t){0}, "");
    }
    g64 stelle = s.art == INS_SAMMLUNG_RING ? (s.anfang + index.ganz) % s.kapazität : index.ganz;
    erg->flüchtig = erg->flüchtig && daten == erg->adresse;
    erg->art = INS_WERT_STELLE;
    erg->datentyp = element;
    erg->adresse = daten + (n64)(stelle * element->größe);
    if (sem_datentyp_ist_maske(dt))
    {
        // Eine Bahn ist als Zahl abgelegt, gilt aber als Wahrheitswert
        g64 bahn = 0;
        w32 lesbar = ins_zahl_lesen(erg->adresse, element->größe, true, &bahn);
        *erg = (INS_wert_t){ .art = INS_WERT_BOOL, .ganz = bahn != 0 };
        return lesbar || ins_scheitern(c, "Dieser Wert ist nicht lesbar", (BIS_text_t){0}, "");
    }
    return true;
}

static w32
ins_unär_auswerten(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg)
{
    g32 op = k->ausdruck->unär.op;
    if (!ins_rechnen(c, k->ausdruck->unär.ausdruck, erg))
    {
        return false;
    }
    if (op == AST_AUSDRUCK_UNÄR_ADRESSE)
    {
        if (erg->art != INS_WERT_STELLE || erg->flüchtig)
        {
            return ins_scheitern(c, "Dieser Wert hat keine Adresse", (BIS_text_t){0}, "");
        }
        erg->art = INS_WERT_ZEIGER;
        return true;
    }
    if (op == AST_AUSDRUCK_UNÄR_DEREF && erg->art == INS_WERT_STELLE && ins_ist_dyn(sem_datentyp_voll(erg->datentyp)))
    {
        return ins_ziel_verfolgen(c, erg);
    }
    if (!ins_laden(c, erg))
    {
        return false;
    }
    if (op == AST_AUSDRUCK_UNÄR_DEREF && erg->art == INS_WERT_ZEIGER)
    {
        erg->art = INS_WERT_STELLE;
        erg->datentyp = sem_datentyp_voll(erg->datentyp);
        return erg->adresse != 0 || ins_scheitern(c, "Der Zeiger ist leer", (BIS_text_t){0}, "");
    }
    if (op == AST_AUSDRUCK_UNÄR_MINUS && erg->art == INS_WERT_DEZIMAL)
    {
        erg->dezimal = -erg->dezimal;
        return true;
    }
    if (op == AST_AUSDRUCK_UNÄR_MINUS && erg->art == INS_WERT_GANZ)
    {
        erg->ganz = (g64)(0 - (n64)erg->ganz);
        erg->vorzeichenlos = false;
        return true;
    }
    if (op == AST_AUSDRUCK_UNÄR_NEGIERUNG && erg->art == INS_WERT_BOOL)
    {
        erg->ganz = erg->ganz == 0;
        return true;
    }
    if (op == AST_AUSDRUCK_UNÄR_INVERTIERUNG && erg->art == INS_WERT_GANZ)
    {
        erg->ganz = ~erg->ganz;
        return true;
    }
    return ins_scheitern(c, "Dieser Operator passt nicht zu dem Wert", (BIS_text_t){0}, "");
}

static w32
ins_ganz_rechnen(INS_rechner_t* c, g32 op, const INS_wert_t* a, const INS_wert_t* b, INS_wert_t* erg)
{
    w32 vorzeichenlos = a->vorzeichenlos || b->vorzeichenlos;
    n64 x = (n64)a->ganz;
    n64 y = (n64)b->ganz;
    *erg = (INS_wert_t){ .art = INS_WERT_GANZ, .vorzeichenlos = vorzeichenlos };
    w32 kleiner = vorzeichenlos ? x < y : a->ganz < b->ganz;
    switch (op)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:
        case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:    erg->ganz = (g64)(x + y); return true;
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:
        case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:    erg->ganz = (g64)(x - y); return true;
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:
        case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:    erg->ganz = (g64)(x * y); return true;
        case AST_AUSDRUCK_BINÄR_DIVISION:
        case AST_AUSDRUCK_BINÄR_MODULO:
        {
            w32 division = op == AST_AUSDRUCK_BINÄR_DIVISION;
            if (y == 0)
            {
                return ins_scheitern(c, "Division durch null", (BIS_text_t){0}, "");
            }
            if (vorzeichenlos)
            {
                erg->ganz = (g64)(division ? x / y : x % y);
            }
            else if (b->ganz == -1)
            {
                erg->ganz = division ? (g64)(0 - x) : 0;
            }
            else
            {
                erg->ganz = division ? a->ganz / b->ganz : a->ganz % b->ganz;
            }
            return true;
        }
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS:  erg->ganz = y < 64 ? (g64)(x << y) : 0; return true;
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS:
            erg->ganz = vorzeichenlos ? (g64)(y < 64 ? x >> y : 0) : a->ganz >> (y < 64 ? y : 63);
            return true;
        case AST_AUSDRUCK_BINÄR_KLEINER:        erg->ganz = kleiner; break;
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH: erg->ganz = kleiner || x == y; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER:         erg->ganz = !kleiner && x != y; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:  erg->ganz = !kleiner; break;
        default: return ins_scheitern(c, "Diesen Operator kennt der Inspektor nicht", (BIS_text_t){0}, "");
    }
    erg->art = INS_WERT_BOOL;
    return true;
}

static w32
ins_dezimal_rechnen(INS_rechner_t* c, g32 op, d64 x, d64 y, INS_wert_t* erg)
{
    *erg = (INS_wert_t){ .art = INS_WERT_DEZIMAL };
    switch (op)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:       erg->dezimal = x + y; return true;
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:    erg->dezimal = x - y; return true;
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION: erg->dezimal = x * y; return true;
        case AST_AUSDRUCK_BINÄR_DIVISION:       erg->dezimal = x / y; return true;
        case AST_AUSDRUCK_BINÄR_MODULO:         erg->dezimal = fmod(x, y); return true;
        case AST_AUSDRUCK_BINÄR_KLEINER:        erg->ganz = x < y; break;
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH: erg->ganz = x <= y; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER:         erg->ganz = x > y; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:  erg->ganz = x >= y; break;
        default: return ins_scheitern(c, "Diesen Operator kennt der Inspektor nicht", (BIS_text_t){0}, "");
    }
    erg->art = INS_WERT_BOOL;
    return true;
}

// `v == /Eintrag`
static w32
ins_variante_vergleichen(INS_rechner_t* c, INS_wert_t* v, BIS_text_t eintrag, w32* gleich)
{
    if (!ins_ziel_verfolgen(c, v))
    {
        return false;
    }
    g64 kennzahl = 0;
    if (v->datentyp->art != SPF_DATENTYP_ART_VARIANTE || sem_datentyp_variante_suchen(v->datentyp, eintrag) < 0)
    {
        return ins_scheitern(c, "Einen Eintrag »", eintrag, "« hat dieser Wert nicht");
    }
    SEM_datentyp_variante_eintrag_t* e = ins_variante_eintrag(v->datentyp, v->adresse, &kennzahl);
    *gleich = e != NULL && bis_text_ist_gleich(e->name, eintrag);
    return true;
}

static w32
ins_binär_auswerten(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg)
{
    g32 op = k->ausdruck->binär.op;
    const SYN_knoten_t* rechts = k->ausdruck->binär.rechts;
    w32 vergleich = op == AST_AUSDRUCK_BINÄR_GLEICH || op == AST_AUSDRUCK_BINÄR_UNGLEICH;
    INS_wert_t a;
    INS_wert_t b;
    if (!ins_rechnen(c, k->ausdruck->binär.links, &a))
    {
        return false;
    }
    if (op == AST_AUSDRUCK_BINÄR_LUND || op == AST_AUSDRUCK_BINÄR_LODER)
    {
        BIS_text_t fehler = {0};
        w32 kurz = false;
        if (!ins_als_bool(&a, &fehler))
        {
            return ins_scheitern(c, "", fehler, "");
        }
        kurz = (a.ganz != 0) == (op == AST_AUSDRUCK_BINÄR_LODER);
        if (!kurz && (!ins_rechnen(c, rechts, &a) || !ins_als_bool(&a, &fehler)))
        {
            return ins_scheitern(c, "", fehler, "");
        }
        *erg = (INS_wert_t){ .art = INS_WERT_BOOL, .ganz = a.ganz != 0 };
        return true;
    }
    if (vergleich)
    {
        w32 gleich = false;
        w32 ok = rechts->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ
            ? ins_variante_vergleichen(c, &a, rechts->ausdruck->variante_kurz.name, &gleich)
            : ins_rechnen(c, rechts, &b) && ins_gleich(c, a, b, &gleich);
        *erg = (INS_wert_t){ .art = INS_WERT_BOOL, .ganz = gleich == (op == AST_AUSDRUCK_BINÄR_GLEICH) };
        return ok;
    }
    if (!ins_rechnen(c, rechts, &b) || !ins_laden(c, &a) || !ins_laden(c, &b))
    {
        return false;
    }
    if (a.art == INS_WERT_GANZ && b.art == INS_WERT_GANZ)
    {
        return ins_ganz_rechnen(c, op, &a, &b, erg);
    }
    if ((a.art != INS_WERT_GANZ && a.art != INS_WERT_DEZIMAL) || (b.art != INS_WERT_GANZ && b.art != INS_WERT_DEZIMAL))
    {
        return ins_scheitern(c, "Damit lässt sich nicht rechnen", (BIS_text_t){0}, "");
    }
    return ins_dezimal_rechnen(c, op, a.art == INS_WERT_GANZ ? (d64)a.ganz : a.dezimal,
        b.art == INS_WERT_GANZ ? (d64)b.ganz : b.dezimal, erg);
}

static w32
ins_rechnen(INS_rechner_t* c, const SYN_knoten_t* k, INS_wert_t* erg)
{
    *erg = (INS_wert_t){0};
    if (k == NULL || k->kategorie != AST_KNOTEN_KATEGORIE_AUSDRUCK || k->ausdruck == NULL)
    {
        return ins_scheitern(c, "Das ist kein Ausdruck", (BIS_text_t){0}, "");
    }
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            *erg = (INS_wert_t){ .art = INS_WERT_GANZ, .ganz = k->ausdruck->ganzzahl.wert,
                .vorzeichenlos = k->ausdruck->ganzzahl.wert < 0 };
            return true;
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
            *erg = (INS_wert_t){ .art = INS_WERT_DEZIMAL, .dezimal = k->ausdruck->dezimalzahl.wert };
            return true;
        case AST_KNOTEN_AUSDRUCK_TEXT:
            *erg = (INS_wert_t){ .art = INS_WERT_TEXT, .text = k->ausdruck->text.wert };
            return true;
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:  return ins_name_auflösen(c, k->ausdruck->bezeichner.wert, erg);
        case AST_KNOTEN_AUSDRUCK_KLAMMER:     return ins_rechnen(c, k->ausdruck->klammer.ausdruck, erg);
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT: return ins_feld_auswerten(c, k, erg);
        case AST_KNOTEN_AUSDRUCK_INDEX:       return ins_index_auswerten(c, k, erg);
        case AST_KNOTEN_AUSDRUCK_UNÄR:        return ins_unär_auswerten(c, k, erg);
        case AST_KNOTEN_AUSDRUCK_BINÄR:       return ins_binär_auswerten(c, k, erg);
        case AST_KNOTEN_AUSDRUCK_AUFRUF:      return ins_aufruf_auswerten(c, k, erg);
        default:
            return ins_scheitern(c, "Solche Ausdrücke wertet der Inspektor nicht aus", (BIS_text_t){0}, "");
    }
}

static BIS_text_t
ins_erste_meldung(SPF_diagnostik_t diagnostik)
{
    for (g32 n = 0; n < bis_feld_anzahl(diagnostik.meldungen); ++n)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diagnostik.meldungen, n);
        if (m->fehler != NULL && m->fehler->text.größe > 0)
        {
            return m->fehler->text;
        }
    }
    return (BIS_text_t){0};
}

// NULL mit Fehlertext, wenn `text` kein vollständiger Ausdruck ist
static SYN_knoten_t*
ins_ausdruck_einlesen(SPF_schöpfer_t* schöpfer, BIS_speicher_t* speicher, BIS_text_t text, BIS_text_t* fehler)
{
    BIS_text_t name = bis_text("<Ausdruck>");
    SPF_lexer_t* lexer = spf_lexer(speicher, name, text);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(schöpfer, name, glieder);
    SYN_knoten_t* knoten = spf_diagnostik_hat_fehler(lexer->diagnostik) ? NULL : spf_syn_ausdruck_einlesen(speicher, syntax);
    if (knoten == NULL || spf_diagnostik_hat_fehler(syntax->diagnostik) || !spf_syn_dateiende(syntax))
    {
        BIS_text_t meldung = ins_erste_meldung(lexer->diagnostik);
        meldung = meldung.größe > 0 ? meldung : ins_erste_meldung(syntax->diagnostik);
        *fehler = meldung.größe > 0 ? meldung : bis_text("Das ist kein vollständiger Ausdruck");
        return NULL;
    }
    return knoten;
}

// Ergebnis und Fehlertext gelten, bis der Speicher `kurz` zurückgesetzt wird, das Ergebnis eines Aufrufs so lange
// wie `stand`
static w32
ins_auswerten(SPF_inspektor_t* i, g32 rahmen, BIS_text_t text, INS_wert_t* erg, BIS_text_t* fehler)
{
    while (text.größe > 0 && strchr(" \t\r\n.", text.daten[text.größe - 1]) != NULL)
    {
        text.größe -= 1; // auch der Punkt am Ende einer Anweisung
    }
    text = ins_text_kopieren(&i->kurz, text);
    SPF_schöpfer_t schöpfer = spf_schöpfer(&i->kurz, &i->kurz, i->bs);
    SYN_knoten_t* knoten = ins_ausdruck_einlesen(&schöpfer, &i->kurz, text, fehler);
    if (knoten == NULL)
    {
        return false;
    }
    INS_rechner_t c = { .i = i, .rahmen = rahmen };
    w32 ok = ins_rechnen(&c, knoten, erg);
    erg->mit_aufruf = c.mit_aufruf;
    *fehler = c.fehler;
    return ok;
}

// Ersetzt in der Meldung eines Protokollpunkts jedes `{Ausdruck}`
static BIS_text_t
ins_protokoll_füllen(SPF_inspektor_t* i, g32 rahmen, BIS_text_t vorlage)
{
    BIS_json_schreiber_t z;
    bis_json_schreiber_init(&z, i->bs);
    for (g64 n = 0; n < vorlage.größe;)
    {
        g64 ende = n;
        while (vorlage.daten[n] == '{' && ende < vorlage.größe && vorlage.daten[ende] != '}')
        {
            ende += 1;
        }
        if (ende == n || ende == vorlage.größe)
        {
            bis_json_schreiber_zeichen(&z, vorlage.daten[n]);
            n += 1;
            continue;
        }
        INS_wert_t wert;
        BIS_text_t fehler = {0};
        BIS_text_t ausdruck = { .daten = vorlage.daten + n + 1, .größe = ende - n - 1 };
        if (!ins_auswerten(i, rahmen, ausdruck, &wert, &fehler))
        {
            bis_json_schreiber_zeichen(&z, '<');
            bis_json_schreiber_roh(&z, fehler.daten, fehler.größe);
            bis_json_schreiber_zeichen(&z, '>');
        }
        else if (wert.art == INS_WERT_STELLE)
        {
            ins_kurz_schreiben(i->ebene, &z, wert.datentyp, wert.adresse, 0);
        }
        else
        {
            ins_rechenwert_schreiben(&z, &wert);
        }
        n = ende + 1;
    }
    bis_json_schreiber_zeichen(&z, '\n');
    BIS_text_t erg = ins_text_kopieren(&i->kurz, bis_json_schreiber_text(&z));
    bis_json_schreiber_zerstören(&z);
    return erg;
}

// Schreibt eine Zahl, einen Wahrheitswert oder einen Zeiger in das Programm
static w32
ins_zuweisen(SPF_inspektor_t* i, const INS_wert_t* ziel, INS_wert_t* wert, BIS_text_t* fehler)
{
    INS_rechner_t c = { .i = i };
    SEM_datentyp_t* dt = ziel->datentyp;
    n64 roh = 0;
    w32 passt = false;
    if (ziel->art != INS_WERT_STELLE || ziel->flüchtig || !ins_laden(&c, wert))
    {
        *fehler = c.fehler.größe > 0 ? c.fehler : *fehler;
        return false;
    }
    if (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL && dt->größe <= 8 && wert->art == INS_WERT_GANZ)
    {
        roh = (n64)wert->ganz;
        g32 frei = 64 - (g32)dt->größe * 8;
        // Der Wert muss nach dem Kürzen auf die Breite derselbe sein
        passt = sem_datentyp_ist_vorzeichenlos(dt)
            ? (wert->ganz >= 0 || wert->vorzeichenlos) && (roh << frei) >> frei == roh
            : !(wert->vorzeichenlos && wert->ganz < 0) && (g64)(roh << frei) >> frei == wert->ganz;
        if (!passt)
        {
            *fehler = bis_text("Die Zahl passt nicht in den Datentyp");
            return false;
        }
    }
    else if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && (wert->art == INS_WERT_GANZ || wert->art == INS_WERT_DEZIMAL))
    {
        d64 lang = wert->art == INS_WERT_GANZ ? (d64)wert->ganz : wert->dezimal;
        d32 kurz = (d32)lang;
        memcpy(&roh, dt->größe == 4 ? (const void*)&kurz : (const void*)&lang, (size_t)dt->größe);
        passt = true;
    }
    else if (dt->art == SPF_DATENTYP_ART_BOOL && wert->art == INS_WERT_BOOL)
    {
        roh = wert->ganz != 0;
        passt = true;
    }
    else if (dt->art == SPF_DATENTYP_ART_ZEIGER && !ins_ist_dyn(dt) && wert->art == INS_WERT_ZEIGER)
    {
        roh = wert->adresse;
        passt = true;
    }
    n64 bisher = 0;
    if (!passt || !ins_lesen(ziel->adresse, &bisher, dt->größe))
    {
        *fehler = bis_text("Ändern lassen sich nur Zahlen, Wahrheitswerte und Zeiger, und nur mit einem passenden Wert");
        return false;
    }
    memcpy((void*)(uintptr_t)ziel->adresse, &roh, (size_t)dt->größe);
    return true;
}
