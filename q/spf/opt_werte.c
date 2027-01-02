// Fasst gleiche Berechnungen und Ladebefehle zusammen (GVN/CSE). Teil von opt.c.
//
// Der Durchlauf geht den Dominator-Baum hinab. Was ein Block berechnet, gilt für alle Blöcke darunter; beim Verlassen
// wird es wieder vergessen. Ein Ladebefehl darf entfallen, wenn derselbe Wert schon geladen oder gespeichert wurde und
// seither nichts denselben Speicher geändert haben kann. Dasselbe gilt für Bedingungen: Hinter `wenn i < n` ist i < n
// wahr, eine zweite Prüfung davon fällt weg.
//
// Ob zwei Zugriffe denselben Speicher treffen können, entscheidet hier nur, was sicher ist: derselbe Anfang mit festem
// Abstand, verschiedene Plätze und Globale, Plätze, deren Adresse die Routine nicht aus der Hand gibt, und Zugriffe mit
// verschiedenem Typ, wenn der Senker sie so markiert hat (`typ_trennt`).

enum
{
    WE_MAX_LADUNGEN = 256,  // so viele geladene Werte zugleich; weitere merkt sich der Durchlauf nicht
    WE_MAX_ÄNDERUNGEN = 48, // schreibt ein Block öfter, gilt bei Zusammenflüssen alles als geändert
    WE_MAX_BEREICH = 256,   // so viele Blöcke zwischen Dominator und Zusammenfluss werden angesehen
};

enum
{
    WE_OFFEN = 0,
    WE_UNWAHR = 1,
    WE_WAHR = 2,
};

// Wohin eine Adresse zeigt: `basis` + `abstand`
typedef struct OPT_ort_t
{
    g32 basis;      // Wert, von dem aus gerechnet wurde
    w32 fest;       // `abstand` ist bekannt
    g64 abstand;
} OPT_ort_t;

typedef struct OPT_änderung_t
{
    w32 alles;      // alles außer Plätzen, die die Routine nicht aus der Hand gibt
    OPT_ort_t ort;
    g64 bytes;      // < 0: unbekannt
    SPF_ir_typ_e typ; // SPEICHERN mit `typ_trennt`, sonst EINHEIT
} OPT_änderung_t;

typedef struct OPT_block_änderungen_t
{
    w32 zu_viele;
    g32 anzahl;
    OPT_änderung_t* liste;
} OPT_block_änderungen_t;

// Was von der Anweisung bleibt, die einen Wert liefert: Sie selbst wandert beim Umschreiben ihres Blocks
typedef struct OPT_herkunft_t
{
    SPF_ir_op_e op;
    g32 op1;
    g64 ganz_wert;
} OPT_herkunft_t;

typedef struct OPT_ausdruck_t
{
    SPF_ir_op_e op;
    SPF_ir_typ_e typ;
    SPF_ir_typ_e quelle;    // Typ von op1
    g32 op1;
    g32 op2;
    g32 argument;           // das Argument von BÜNDEL_WÄHLEN, sonst UNGÜLTIG
    g64 ganz_wert;
    g64 ganz_hoch;
    n64 dezimal_bits;
    g32 wert;
    g32 eimer;
    g32 nächster;   // Index im selben Eimer oder -1
} OPT_ausdruck_t;

typedef struct OPT_ladung_t
{
    g32 adresse;
    OPT_ort_t ort;
    SPF_ir_typ_e typ;
    g32 wert;
    w32 gültig;
    w32 typ_trennt;
    g32 stand;      // OPT_werte_t.typ_stand, als die Ladung entstand
} OPT_ladung_t;

typedef struct OPT_werte_t
{
    BIS_speicher_t* arbeit;
    SPF_ir_routine_t* r;
    OPT_dominatoren_t dom;
    g32 wert_anz;
    g32* ersatz;
    OPT_herkunft_t* herkunft; // op == UNGÜLTIG: Block-Parameter
    OPT_ort_t* orte;
    n8* entkommt;           // ALLOKA, deren Adresse die Routine aus der Hand gibt
    n8* wissen;             // was hier über Bedingungen schon feststeht
    OPT_block_änderungen_t* änderungen;

    g32* eimer;
    g32 eimer_maske;
    OPT_ausdruck_t* ausdrücke;
    g32 ausdruck_anz;

    OPT_ladung_t ladungen[WE_MAX_LADUNGEN];
    g32 ladung_anz;
    g32* ungültig;          // Stapel der Ladungen, die ein Schreiben entwertet hat
    g32 ungültig_anz;
    g32 ungültig_platz;
    // So oft blieb eine Ladung nur wegen ihres Typs gültig. Das reicht, um ein LADEN zu sparen, aber kein SPEICHERN: Gibt
    // ein Speicherwirt den Platz für einen anderen Typ neu aus, stehen dort inzwischen andere Bytes
    g32 typ_stand;

    n8* im_bereich;
    g32* bereich;

    g32 gespart;
} OPT_werte_t;

static g32
we_wert(const OPT_werte_t* w, g32 id)
{
    return opt_ersatz_auflösen(w->ersatz, w->wert_anz, id);
}

// --- Adressen ---

static const OPT_herkunft_t*
we_herkunft(const OPT_werte_t* w, g32 wert, SPF_ir_op_e op)
{
    return wert >= 0 && wert < w->wert_anz && w->herkunft[wert].op == op ? &w->herkunft[wert] : NULL;
}

static OPT_ort_t
we_ort(const OPT_werte_t* w, g32 adresse)
{
    return adresse >= 0 && adresse < w->wert_anz ? w->orte[adresse]
        : (OPT_ort_t){ .basis = SPF_IR_WERT_UNGÜLTIG };
}

static g64
we_index_abstand(const OPT_werte_t* w, const SPF_ir_anweisung_t* a, w32* bekannt)
{
    const OPT_herkunft_t* index = we_herkunft(w, we_wert(w, a->op2), SPF_IR_OP_KONST_GANZ);
    g64 abstand = 0;
    *bekannt = index != NULL &&
        !__builtin_mul_overflow(index->ganz_wert, a->ganz_wert, &abstand);
    return abstand;
}

static void
we_ort_berechnen(OPT_werte_t* w, const SPF_ir_anweisung_t* a)
{
    OPT_ort_t ort = { .basis = a->ziel, .fest = true };
    if (a->op == SPF_IR_OP_KOPIE)
    {
        ort = we_ort(w, a->op1);
    }
    else if (a->op == SPF_IR_OP_ADRESSE_VERSATZ || a->op == SPF_IR_OP_ADRESSE_INDEX)
    {
        w32 bekannt = true;
        g64 dazu = a->op == SPF_IR_OP_ADRESSE_VERSATZ ? a->ganz_wert : we_index_abstand(w, a, &bekannt);
        ort = we_ort(w, a->op1);
        ort.fest = ort.fest && bekannt && !__builtin_add_overflow(ort.abstand, dazu, &ort.abstand);
    }
    w->orte[a->ziel] = ort;
}

// Ein Platz, den nur diese Routine kennt
static w32
we_ist_eigen(const OPT_werte_t* w, g32 basis)
{
    return we_herkunft(w, basis, SPF_IR_OP_ALLOKA) != NULL && !w->entkommt[basis];
}

static w32
we_trifft(const OPT_werte_t* w, const OPT_änderung_t* ä, const OPT_ort_t* ort, g64 bytes)
{
    if (ä->alles)
    {
        return !we_ist_eigen(w, ort->basis);
    }
    if (ä->ort.basis < 0 || ort->basis < 0)
    {
        return true;
    }
    if (ä->ort.basis == ort->basis)
    {
        return !ä->ort.fest || !ort->fest || ä->bytes < 0 ||
            (ä->ort.abstand < ort->abstand + bytes && ort->abstand < ä->ort.abstand + ä->bytes);
    }
    if (we_ist_eigen(w, ort->basis) || we_ist_eigen(w, ä->ort.basis))
    {
        return false;
    }
    const OPT_herkunft_t* a = &w->herkunft[ä->ort.basis];
    const OPT_herkunft_t* b = &w->herkunft[ort->basis];
    if (b->op == SPF_IR_OP_KONST_TEXT)
    {
        return false; // steht im unveränderlichen Textpool
    }
    w32 a_bekannt = a->op == SPF_IR_OP_ALLOKA || a->op == SPF_IR_OP_GLOBAL_ADRESSE;
    w32 b_bekannt = b->op == SPF_IR_OP_ALLOKA || b->op == SPF_IR_OP_GLOBAL_ADRESSE;
    w32 dasselbe_globale = a->op == SPF_IR_OP_GLOBAL_ADRESSE && b->op == a->op && a->ganz_wert == b->ganz_wert;
    return !a_bekannt || !b_bekannt || dasselbe_globale;
}

// Was ändert die Anweisung im Speicher? false: nichts
static w32
we_änderung(const OPT_werte_t* w, const SPF_ir_anweisung_t* a, OPT_änderung_t* ä)
{
    *ä = (OPT_änderung_t){ .ort = we_ort(w, a->op1), .bytes = -1 };
    switch (a->op)
    {
        case SPF_IR_OP_SPEICHERN:
            ä->bytes = spf_ir_typ_byte_größe(a->typ);
            ä->typ = a->typ_trennt ? a->typ : SPF_IR_TYP_EINHEIT;
            return true;
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_NULLEN:
            ä->bytes = a->ganz_wert;
            return true;
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
            return true;
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_MATHE:
        case SPF_IR_OP_ERGEBNIS:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_TEXT_VERGLEICHEN:
        case SPF_IR_OP_SPRUNG:
        case SPF_IR_OP_VERZWEIGUNG:
        case SPF_IR_OP_RÜCKGABE:
        case SPF_IR_OP_PANIK:
            return false;
        default:
            // Was unbenutzt entfallen dürfte, schreibt auch nichts
            if (opt_anweisung_ist_rein(a, false))
            {
                return false;
            }
            ä->alles = true;
            return true;
    }
}

static void
we_gibt_weiter(OPT_werte_t* w, g32 wert)
{
    OPT_ort_t ort = we_ort(w, wert);
    if (ort.basis >= 0)
    {
        w->entkommt[ort.basis] = 1;
    }
}

static void
we_herkunft_merken(OPT_werte_t* w, const SPF_ir_anweisung_t* a)
{
    w->herkunft[a->ziel] = (OPT_herkunft_t){ .op = a->op, .op1 = a->op1, .ganz_wert = a->ganz_wert };
}

// Orte aller Werte und entkommene Plätze
static void
we_orte_suchen(OPT_werte_t* w)
{
    SPF_ir_routine_t* r = w->r;
    for (g32 i = 0; i < w->wert_anz; ++i)
    {
        w->orte[i] = (OPT_ort_t){ .basis = i, .fest = true };
    }
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->ziel >= 0)
            {
                we_herkunft_merken(w, a);
                we_ort_berechnen(w, a);
            }
        }
    }
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            switch (a->op)
            {
                case SPF_IR_OP_ADRESSE_VERSATZ:
                case SPF_IR_OP_ADRESSE_INDEX:
                case SPF_IR_OP_KOPIE:
                case SPF_IR_OP_LADEN:
                case SPF_IR_OP_NULLEN:
                case SPF_IR_OP_KOPIEREN:
                case SPF_IR_OP_SPEICHER_KOPIEREN:
                case SPF_IR_OP_SPEICHER_SETZEN:
                case SPF_IR_OP_SPEICHER_VERGLEICHEN:
                    continue;
                case SPF_IR_OP_SPEICHERN:
                    we_gibt_weiter(w, a->op2);
                    continue;
                default:
                    break;
            }
            we_gibt_weiter(w, a->op1);
            we_gibt_weiter(w, a->op2);
            for (g32 m = 0; m < a->arg_anzahl && a->arg_start >= 0; ++m)
            {
                we_gibt_weiter(w, bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + m)));
            }
            for (g32 m = 0; a->op == SPF_IR_OP_VERZWEIGUNG && m < a->sonst_arg_anzahl && a->sonst_arg_start >= 0; ++m)
            {
                we_gibt_weiter(w, bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + m)));
            }
        }
    }
}

// Was jeder Block ändert
static void
we_änderungen_suchen(OPT_werte_t* w)
{
    SPF_ir_routine_t* r = w->r;
    OPT_änderung_t puffer[WE_MAX_ÄNDERUNGEN];
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        g32 b_id = w->dom.rpo[k];
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);
        OPT_block_änderungen_t* ä = &w->änderungen[b_id];
        w32 alles = false;
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen) && !ä->zu_viele; ++ai)
        {
            OPT_änderung_t neu;
            if (!we_änderung(w, bis_sf_element(&b->anweisungen, ai), &neu) ||
                (alles && (neu.alles || !we_ist_eigen(w, neu.ort.basis))))
            {
                continue;
            }
            if (ä->anzahl == WE_MAX_ÄNDERUNGEN)
            {
                ä->zu_viele = true;
                break;
            }
            alles = alles || neu.alles;
            puffer[ä->anzahl++] = neu;
        }
        if (ä->anzahl > 0 && !ä->zu_viele)
        {
            ä->liste = w->arbeit->Anfordern(w->arbeit, (g64)ä->anzahl * (g64)sizeof(OPT_änderung_t));
            memcpy(ä->liste, puffer, (size_t)ä->anzahl * sizeof(OPT_änderung_t));
        }
    }
}

// --- Ladungen ---

static void
we_entwerten(OPT_werte_t* w, g32 i)
{
    if (!w->ladungen[i].gültig)
    {
        return;
    }
    if (w->ungültig_anz == w->ungültig_platz)
    {
        g32 platz = w->ungültig_platz * 2;
        g32* neu = w->arbeit->Anfordern(w->arbeit, (g64)platz * (g64)sizeof(g32));
        memcpy(neu, w->ungültig, (size_t)w->ungültig_anz * sizeof(g32));
        w->ungültig = neu;
        w->ungültig_platz = platz;
    }
    w->ladungen[i].gültig = false;
    w->ungültig[w->ungültig_anz++] = i;
}

static void
we_ändern(OPT_werte_t* w, const OPT_änderung_t* ä)
{
    for (g32 i = 0; i < w->ladung_anz; ++i)
    {
        const OPT_ladung_t* l = &w->ladungen[i];
        if (!l->gültig || !we_trifft(w, ä, &l->ort, spf_ir_typ_byte_größe(l->typ)))
        {
            continue;
        }
        if (l->typ_trennt && spf_ir_zugriffe_getrennt(ä->typ, l->typ))
        {
            w->typ_stand += 1;
            continue;
        }
        we_entwerten(w, i);
    }
}

// Index der Ladung, die dasselbe liefert, sonst -1. `typ_trennt` wie an dem Befehl, der sie nutzen will: Ein Zugriff, der
// alles treffen kann, sieht auch, was eine Ladung nur wegen ihres Typs nicht bemerkt hat
static g32
we_ladung_suchen(const OPT_werte_t* w, g32 adresse, SPF_ir_typ_e typ, w32 typ_trennt)
{
    OPT_ort_t ort = we_ort(w, adresse);
    for (g32 i = w->ladung_anz; i-- > 0;)
    {
        const OPT_ladung_t* l = &w->ladungen[i];
        if (l->gültig && l->typ == typ && (typ_trennt || l->stand == w->typ_stand) && (l->adresse == adresse ||
            (l->ort.fest && ort.fest && l->ort.basis == ort.basis && l->ort.abstand == ort.abstand)))
        {
            return i;
        }
    }
    return -1;
}

static void
we_ladung_merken(OPT_werte_t* w, const SPF_ir_anweisung_t* a, g32 wert)
{
    if (w->ladung_anz < WE_MAX_LADUNGEN)
    {
        w->ladungen[w->ladung_anz++] = (OPT_ladung_t){
            .adresse = a->op1, .ort = we_ort(w, a->op1), .typ = a->typ, .wert = wert, .gültig = true,
            .typ_trennt = a->typ_trennt, .stand = w->typ_stand };
    }
}

// Mehrere Wege führen vom Dominator hierher: Was die Blöcke dazwischen ändern, gilt nicht mehr
static void
we_zusammenfluss(OPT_werte_t* w, g32 b_id)
{
    g32 idom = w->dom.idom[b_id];
    g32 anzahl = 0;
    w32 alles = false;
    const SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)b_id);
    for (g32 fertig = -1; fertig < anzahl && !alles; ++fertig)
    {
        const SPF_ir_block_t* hier = fertig < 0 ? b : bis_sf_element(&w->r->blöcke, (n64)w->bereich[fertig]);
        for (n64 pi = 0; pi < bis_sf_anzahl(&hier->vorgänger); ++pi)
        {
            g32 von = bis_sf_wert(&hier->vorgänger, pi);
            if (von == idom || w->im_bereich[von] || w->dom.idom[von] == SPF_IR_BLOCK_UNGÜLTIG)
            {
                continue;
            }
            if (anzahl == WE_MAX_BEREICH)
            {
                alles = true;
                break;
            }
            w->im_bereich[von] = 1;
            w->bereich[anzahl++] = von;
        }
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        const OPT_block_änderungen_t* ä = &w->änderungen[w->bereich[i]];
        w->im_bereich[w->bereich[i]] = 0;
        alles = alles || ä->zu_viele;
        for (g32 k = 0; k < ä->anzahl && !alles; ++k)
        {
            we_ändern(w, &ä->liste[k]);
        }
    }
    for (g32 i = 0; i < w->ladung_anz && alles; ++i)
    {
        we_entwerten(w, i);
    }
}

// --- Ausdrücke ---

// Liefert die Anweisung bei gleichen Operanden immer denselben Wert? Wer dabei anhalten kann (Überlauf, Teilen durch 0),
// hätte das schon beim ersten Mal getan
static w32
we_ist_ausdruck(const SPF_ir_anweisung_t* a)
{
    if (a->arg_anzahl > 1)
    {
        return false;
    }
    switch (a->op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_MATHE:
            return true;
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_PROZESSOR_KANN:
        case SPF_IR_OP_RÜCKRUF_ADRESSE:
            return false;
        case SPF_IR_OP_VTABLE_ADRESSE:
            return !a->standard_wirt; // daran erkennt ir.c, wohin der Standard-Speicherwirt führt
        default:
            return opt_anweisung_ist_rein(a, false);
    }
}

static w32
we_ist_vertauschbar(const SPF_ir_anweisung_t* a)
{
    switch (a->op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
            return spf_ir_typ_ist_ganzzahl(spf_ir_typ_bahn(a->typ));
        default:
            return false;
    }
}

static n64
we_mischen(n64 h, n64 x)
{
    h = (h ^ x) * 0x9E3779B97F4A7C15ULL;
    return h ^ (h >> 29);
}

static n64
we_dezimal_bits(d64 d)
{
    n64 bits = 0;
    memcpy(&bits, &d, sizeof(bits));
    return bits;
}

// Sucht einen gleichen Ausdruck; gibt es keinen, merkt er sich diesen. UNGÜLTIG: keiner
static g32
we_ausdruck(OPT_werte_t* w, const SPF_ir_anweisung_t* a)
{
    w32 tauschen = we_ist_vertauschbar(a) && a->op1 > a->op2;
    OPT_ausdruck_t s = {
        .op = a->op,
        .typ = a->typ,
        .quelle = a->op1 >= 0 ? bis_sf_wert(&w->r->wert_typen, (n64)a->op1) : SPF_IR_TYP_EINHEIT,
        .op1 = tauschen ? a->op2 : a->op1,
        .op2 = tauschen ? a->op1 : a->op2,
        .argument = a->arg_anzahl > 0
            ? we_wert(w, bis_sf_wert(&w->r->aufruf_argumente, (n64)a->arg_start)) : SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = a->ganz_wert,
        .ganz_hoch = a->ganz_hoch,
        .dezimal_bits = we_dezimal_bits(a->dezimal_wert),
        .wert = a->ziel,
    };
    n64 h = we_mischen((n64)s.op, (n64)s.typ);
    h = we_mischen(h, ((n64)(n32)s.op1 << 32) | (n32)s.op2);
    h = we_mischen(h, (n64)s.ganz_wert);
    h = we_mischen(h, (n64)s.ganz_hoch ^ s.dezimal_bits);
    s.eimer = (g32)(h & (n64)w->eimer_maske);
    for (g32 i = w->eimer[s.eimer]; i >= 0; i = w->ausdrücke[i].nächster)
    {
        const OPT_ausdruck_t* e = &w->ausdrücke[i];
        if (e->op == s.op && e->typ == s.typ && e->quelle == s.quelle && e->op1 == s.op1 && e->op2 == s.op2 &&
            e->argument == s.argument && e->ganz_wert == s.ganz_wert && e->ganz_hoch == s.ganz_hoch &&
            e->dezimal_bits == s.dezimal_bits)
        {
            return e->wert;
        }
    }
    s.nächster = w->eimer[s.eimer];
    w->ausdrücke[w->ausdruck_anz] = s;
    w->eimer[s.eimer] = w->ausdruck_anz++;
    return SPF_IR_WERT_UNGÜLTIG;
}

// --- Durchlauf ---

// Adressen auf eine Form bringen: ein fester Abstand von einer Basis statt einer Kette davon
static void
we_adresse_vereinfachen(OPT_werte_t* w, SPF_ir_anweisung_t* a)
{
    if (a->op == SPF_IR_OP_ADRESSE_INDEX)
    {
        w32 bekannt = false;
        g64 abstand = we_index_abstand(w, a, &bekannt);
        if (!bekannt)
        {
            return;
        }
        a->op = SPF_IR_OP_ADRESSE_VERSATZ;
        a->op2 = SPF_IR_WERT_UNGÜLTIG;
        a->ganz_wert = abstand;
    }
    const OPT_herkunft_t* davor = we_herkunft(w, a->op1, SPF_IR_OP_ADRESSE_VERSATZ);
    g64 summe = 0;
    if (davor != NULL &&
        !__builtin_add_overflow(davor->ganz_wert, a->ganz_wert, &summe))
    {
        a->op1 = we_wert(w, davor->op1);
        a->ganz_wert = summe;
    }
    if (a->ganz_wert == 0)
    {
        a->op = SPF_IR_OP_KOPIE;
    }
}

// true: Die Anweisung wird nicht mehr gebraucht
static w32
we_anweisung(OPT_werte_t* w, SPF_ir_anweisung_t* a)
{
    opt_anweisung_operanden_ersetzen(w->r, a, w->ersatz, w->wert_anz);
    if (a->op == SPF_IR_OP_ADRESSE_VERSATZ || a->op == SPF_IR_OP_ADRESSE_INDEX)
    {
        we_adresse_vereinfachen(w, a);
    }
    if (a->ziel >= 0)
    {
        we_ort_berechnen(w, a);
    }

    g32 gleich = SPF_IR_WERT_UNGÜLTIG;
    if (a->op == SPF_IR_OP_KOPIE && a->ziel >= 0)
    {
        w->ersatz[a->ziel] = a->op1;
        return true;
    }
    if (a->op == SPF_IR_OP_LADEN && a->ziel >= 0)
    {
        g32 ladung = we_ladung_suchen(w, a->op1, a->typ, a->typ_trennt);
        if (ladung >= 0)
        {
            gleich = w->ladungen[ladung].wert;
        }
        else
        {
            we_ladung_merken(w, a, a->ziel);
        }
    }
    else if (a->op == SPF_IR_OP_SPEICHERN)
    {
        g32 ladung = we_ladung_suchen(w, a->op1, a->typ, false);
        if (ladung >= 0 && w->ladungen[ladung].wert == a->op2)
        {
            w->gespart += 1;
            return true; // steht schon dort
        }
        OPT_änderung_t ä;
        we_änderung(w, a, &ä);
        we_ändern(w, &ä);
        if (bis_sf_wert(&w->r->wert_typen, (n64)a->op2) == a->typ)
        {
            we_ladung_merken(w, a, a->op2);
        }
    }
    else if (a->ziel >= 0 && we_ist_ausdruck(a))
    {
        gleich = we_ausdruck(w, a);
    }
    else
    {
        OPT_änderung_t ä;
        if (we_änderung(w, a, &ä))
        {
            we_ändern(w, &ä);
        }
    }

    if (gleich != SPF_IR_WERT_UNGÜLTIG)
    {
        w->ersatz[a->ziel] = gleich;
        w->gespart += 1;
        return true;
    }
    return false;
}

static void
we_block(OPT_werte_t* w, g32 b_id)
{
    SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)b_id);
    g32 ausdrücke_vorher = w->ausdruck_anz;
    g32 ladungen_vorher = w->ladung_anz;
    g32 ungültig_vorher = w->ungültig_anz;
    g32 bedingung = SPF_IR_WERT_UNGÜLTIG;

    if (b_id != 0)
    {
        g32 idom = w->dom.idom[b_id];
        if (bis_sf_anzahl(&b->vorgänger) != 1)
        {
            we_zusammenfluss(w, b_id);
        }
        else
        {
            const SPF_ir_block_t* davor = bis_sf_element(&w->r->blöcke, (n64)idom);
            const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&davor->anweisungen);
            if (schluss->op == SPF_IR_OP_VERZWEIGUNG && schluss->block_dann != schluss->block_sonst &&
                schluss->op1 >= 0 && w->wissen[schluss->op1] == WE_OFFEN)
            {
                bedingung = schluss->op1;
                w->wissen[bedingung] = schluss->block_dann == b_id ? WE_WAHR : WE_UNWAHR;
            }
        }
    }

    n64 bleibt = 0;
    n64 anzahl = bis_sf_anzahl(&b->anweisungen);
    for (n64 ai = 0; ai < anzahl; ++ai)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
        if (we_anweisung(w, &a))
        {
            continue;
        }
        n8 wissen = a.op == SPF_IR_OP_VERZWEIGUNG && a.op1 >= 0 ? w->wissen[a.op1] : WE_OFFEN;
        if (wissen != WE_OFFEN)
        {
            if (wissen == WE_UNWAHR)
            {
                a.block_dann = a.block_sonst;
                a.arg_start = a.sonst_arg_start;
                a.arg_anzahl = a.sonst_arg_anzahl;
            }
            a.op = SPF_IR_OP_SPRUNG;
            a.op1 = SPF_IR_WERT_UNGÜLTIG;
            a.block_sonst = SPF_IR_BLOCK_UNGÜLTIG;
            a.sonst_arg_start = 0;
            a.sonst_arg_anzahl = 0;
            w->gespart += 1;
        }
        if (a.ziel >= 0)
        {
            we_herkunft_merken(w, &a);
        }
        *bis_sf_element(&b->anweisungen, bleibt++) = a;
    }
    opt_anweisungen_kürzen(b, bleibt);

    for (g32 kind = w->dom.kopf[b_id]; kind != SPF_IR_BLOCK_UNGÜLTIG; kind = w->dom.nächstes[kind])
    {
        we_block(w, kind);
    }

    if (bedingung != SPF_IR_WERT_UNGÜLTIG)
    {
        w->wissen[bedingung] = WE_OFFEN;
    }
    while (w->ungültig_anz > ungültig_vorher)
    {
        w->ladungen[w->ungültig[--w->ungültig_anz]].gültig = true;
    }
    w->ladung_anz = ladungen_vorher;
    while (w->ausdruck_anz > ausdrücke_vorher)
    {
        const OPT_ausdruck_t* e = &w->ausdrücke[--w->ausdruck_anz];
        w->eimer[e->eimer] = e->nächster;
    }
}

// Nur Orte der Adressen und entkommene Plätze; das genügt, um einzelne Anweisungen zu beurteilen
static OPT_werte_t
we_orte_anlegen(BIS_speicher_t* arbeit, SPF_ir_routine_t* r, OPT_dominatoren_t dom)
{
    g32 wert_anz = r->nächste_wert_id;
    OPT_werte_t w = {
        .arbeit = arbeit,
        .r = r,
        .dom = dom,
        .wert_anz = wert_anz,
        .ersatz = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g32)),
        .herkunft = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(OPT_herkunft_t)),
        .orte = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(OPT_ort_t)),
        .entkommt = arbeit->Anfordern(arbeit, (g64)wert_anz),
    };
    for (g32 i = 0; i < wert_anz; ++i)
    {
        w.ersatz[i] = SPF_IR_WERT_UNGÜLTIG;
    }
    we_orte_suchen(&w);
    return w;
}

// Alle Tabellen für die Routine: Orte der Adressen, entkommene Plätze und was jeder Block ändert
static OPT_werte_t
we_anlegen(BIS_speicher_t* arbeit, SPF_ir_routine_t* r)
{
    g32 block_anz = (g32)bis_sf_anzahl(&r->blöcke);
    g32 wert_anz = r->nächste_wert_id;
    g32 eimer_anz = 64;
    while (eimer_anz < wert_anz && eimer_anz < (1 << 20))
    {
        eimer_anz *= 2;
    }
    OPT_werte_t w = we_orte_anlegen(arbeit, r, opt_dominatoren_berechnen(arbeit, r));
    w.wissen = arbeit->Anfordern(arbeit, (g64)wert_anz);
    w.änderungen = arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(OPT_block_änderungen_t));
    w.eimer = arbeit->Anfordern(arbeit, (g64)eimer_anz * (g64)sizeof(g32));
    w.eimer_maske = eimer_anz - 1;
    w.ausdrücke = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(OPT_ausdruck_t));
    w.ungültig = arbeit->Anfordern(arbeit, (g64)WE_MAX_LADUNGEN * (g64)sizeof(g32));
    w.ungültig_platz = WE_MAX_LADUNGEN;
    w.im_bereich = arbeit->Anfordern(arbeit, (g64)block_anz);
    w.bereich = arbeit->Anfordern(arbeit, (g64)WE_MAX_BEREICH * (g64)sizeof(g32));
    for (g32 i = 0; i < eimer_anz; ++i)
    {
        w.eimer[i] = -1;
    }
    we_änderungen_suchen(&w);
    return w;
}

w32
spf_opt_routine_gleiche_werte(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) == 0 || r->nächste_wert_id <= 0)
    {
        return false;
    }
    spf_ir_cfg_neu_aufbauen(speicher, r);

    OPT_werte_t w = we_anlegen(arbeit, r);
    we_block(&w, 0);
    // Argumente auf Rückwärtskanten kannten ihren Ersatz noch nicht
    opt_routine_alle_operanden_ersetzen(r, w.ersatz, w.wert_anz);
    spf_ir_cfg_neu_aufbauen(speicher, r);
    if (stat != NULL)
    {
        stat->gleiche_werte += w.gespart;
    }
    return w.gespart > 0;
}
