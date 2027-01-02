// Backends aus Erweiterungen und wie sie die IR lesen (k/extensions.md 4). Wird von erweiterung.c eingebunden.
//
// Die Erweiterung liest die IR über Nummern. Jede Auskunft prüft sie, denn eine falsche Nummer soll höchstens eine leere
// Antwort liefern. Was das Programm nie erreicht, sieht sie nicht: Dafür muss sie auch nichts können.

typedef struct ERW_bau_t
{
    const SPF_backend_auftrag_t* auftrag;
    SPF_ir_modul_t* modul;
    const n8* erreichbar; // je Routine; NULL: alle
    char* ausgabe;
    g64 größe;
    g64 platz;
    w32 voll; // kein Speicher mehr
    w32 geändert;   // Durchlauf
    w32 abgelehnt;  // eine Änderung ging nicht und ist gemeldet
} ERW_bau_t;

// SSS_typ_e
static uint32_t
erw_ir_typ(SPF_ir_typ_e typ)
{
    // Ohne `default`: Der Übersetzer warnt, wenn hier ein Typ fehlt
#define TYP(N) case SPF_IR_TYP_##N: return SSS_TYP_##N;
    switch (typ)
    {
        TYP(EINHEIT) TYP(BOOL) TYP(G8) TYP(G16) TYP(G32) TYP(G64) TYP(N8) TYP(N16) TYP(N32) TYP(N64) TYP(D32) TYP(D64)
        TYP(ZEIGER) TYP(TEXT) TYP(G128) TYP(N128) TYP(G8X16) TYP(G16X8) TYP(G32X4) TYP(G64X2) TYP(N8X16) TYP(N16X8)
        TYP(N32X4) TYP(N64X2) TYP(D32X4) TYP(D64X2)
        // Ein Backend sieht nur geteilte Bündel
        TYP(G8X32) TYP(G16X16) TYP(G32X8) TYP(G64X4) TYP(N8X32) TYP(N16X16) TYP(N32X8) TYP(N64X4) TYP(D32X8) TYP(D64X4)
    }
#undef TYP
    return 0;
}

// SSS_befehl_art_e
static uint32_t
erw_ir_befehl(SPF_ir_op_e op)
{
#define BEFEHL(N) case SPF_IR_OP_##N: return SSS_BEFEHL_##N;
    switch (op)
    {
        BEFEHL(KONST_GANZ) BEFEHL(KONST_DEZIMAL) BEFEHL(KONST_BOOL) BEFEHL(KONST_TEXT) BEFEHL(KONST_NICHTS)
        BEFEHL(PARAMETER) BEFEHL(KOPIE) BEFEHL(WANDELN) BEFEHL(ADD) BEFEHL(SUB) BEFEHL(MUL) BEFEHL(DIV) BEFEHL(MOD)
        BEFEHL(NEG) BEFEHL(ADD_UMBRUCH) BEFEHL(SUB_UMBRUCH) BEFEHL(MUL_UMBRUCH) BEFEHL(NICHT) BEFEHL(BIT_NICHT)
        BEFEHL(BIT_UND) BEFEHL(BIT_ODER) BEFEHL(BIT_XOR) BEFEHL(SCHIEBEN_LINKS) BEFEHL(SCHIEBEN_RECHTS) BEFEHL(MATHE)
        BEFEHL(GLEICH) BEFEHL(UNGLEICH) BEFEHL(KLEINER) BEFEHL(KLEINER_GLEICH) BEFEHL(GRÖSSER) BEFEHL(GRÖSSER_GLEICH)
        BEFEHL(TEXT_VERGLEICHEN) BEFEHL(ALLOKA) BEFEHL(GLOBAL_ADRESSE) BEFEHL(VTABLE_ADRESSE) BEFEHL(ROUTINE_ADRESSE)
        BEFEHL(RÜCKRUF_ADRESSE) BEFEHL(ADRESSE_VERSATZ) BEFEHL(ADRESSE_INDEX) BEFEHL(LADEN) BEFEHL(SPEICHERN)
        BEFEHL(KOPIEREN) BEFEHL(NULLEN) BEFEHL(SPEICHER_KOPIEREN) BEFEHL(SPEICHER_SETZEN) BEFEHL(SPEICHER_VERGLEICHEN)
        BEFEHL(ATOMAR_LADEN) BEFEHL(ATOMAR_SPEICHERN) BEFEHL(ATOMAR_ADDIEREN) BEFEHL(ATOMAR_TAUSCHEN)
        BEFEHL(ATOMAR_TAUSCHEN_WENN) BEFEHL(FADEN_STARTEN) BEFEHL(FADEN_WARTEN) BEFEHL(FADEN_LOSLÖSEN)
        BEFEHL(FASER_STARTEN) BEFEHL(FASER_NACHGEBEN) BEFEHL(ADRESSE_WARTEN) BEFEHL(ADRESSE_WECKEN) BEFEHL(FASER_DIENST)
        BEFEHL(AUFRUF)
        BEFEHL(AUFRUF_INDIREKT) BEFEHL(ERGEBNIS) BEFEHL(UMGEBUNG_LADEN) BEFEHL(UMGEBUNG_SETZEN)
        BEFEHL(UMGEBUNG_MERKEN) BEFEHL(AUSGABE) BEFEHL(PROTOKOLL_ZEILE) BEFEHL(LECK_MELDEN) BEFEHL(PROGRAMM_ARGUMENTE)
        BEFEHL(PROZESSOR_KANN) BEFEHL(STAPELVERLAUF) BEFEHL(SPRUNG) BEFEHL(VERZWEIGUNG) BEFEHL(RÜCKGABE) BEFEHL(PANIK) BEFEHL(KONST_BÜNDEL)
        BEFEHL(BÜNDEL_ALLE) BEFEHL(BÜNDEL_BAHN_LESEN) BEFEHL(BÜNDEL_BAHN_SETZEN) BEFEHL(BÜNDEL_WÄHLEN)
        BEFEHL(BÜNDEL_BITS) BEFEHL(BÜNDEL_ORDNEN) BEFEHL(BÜNDEL_RECHNEN) BEFEHL(BÜNDEL_FÜGEN) BEFEHL(BÜNDEL_HÄLFTE)
        BEFEHL(WERKBANK) // von einem Backend weist ihn spf/bau.c vorher ab, wenn er erreichbar ist
        case SPF_IR_OP_WÄHLEN: // entsteht erst im x64-Backend
        case SPF_IR_OP_UNGÜLTIG: return 0;
    }
#undef BEFEHL
    return 0;
}

// Diese Nummern stehen unübersetzt in `zahl`
#define GLEICH(A, B) _Static_assert((int)(A) == (int)(B), "Nummern in erw/sss_erweiterung.h")
GLEICH(SPF_MATHE_WURZEL, SSS_MATHE_WURZEL);
GLEICH(SPF_MATHE_LOG10, SSS_MATHE_LOG10);
GLEICH(SPF_MATHE_ABS, SSS_MATHE_ABS);
GLEICH(SPF_MATHE_ATAN2, SSS_MATHE_ATAN2);
GLEICH(SPF_MATHE_ANZAHL, SSS_MATHE_POTENZ + 1);
GLEICH(SYN_AUSGABE_WERT, SSS_AUSGABE_WERT);
GLEICH(SYN_AUSGABE_ROH, SSS_AUSGABE_ROH);
GLEICH(SYN_AUSGABE_DEZIMAL_BYTES, SSS_AUSGABE_DEZIMAL_BYTES);
GLEICH(SYN_AUSGABE_ANFANG, SSS_AUSGABE_ANFANG);
GLEICH(SYN_AUSGABE_ENDE, SSS_AUSGABE_ENDE);
GLEICH(SYN_AUSGABE_ROH_TEXT, SSS_AUSGABE_ROH_TEXT);
GLEICH(SYN_AUSGABE_TEIL, SSS_AUSGABE_TEIL);
GLEICH(SPF_BÜNDEL_MIN, SSS_BÜNDEL_MIN);
GLEICH(SPF_BÜNDEL_MITTEL, SSS_BÜNDEL_MITTEL);
GLEICH(SPF_BÜNDEL_TAFEL, SSS_BÜNDEL_TAFEL);
GLEICH(SPF_BÜNDEL_BETRAG, SSS_BÜNDEL_BETRAG);
GLEICH(SPF_BÜNDEL_UMDEUTEN, SSS_BÜNDEL_UMDEUTEN);
#undef GLEICH

// --- Anmelden ------------------------------------------------------------------------------------

static void
erw_backend(SSS_lauf_t* lauf, uint32_t liefert)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    if (liefert != SSS_LIEFERT_OBJEKT && liefert != SSS_LIEFERT_DATEI)
    {
        lauf->backend_falsch = true;
        return;
    }
    lauf->erweiterung->liefert = liefert;
}

static void
erw_kann(SSS_lauf_t* lauf, uint32_t fähigkeit)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    if (fähigkeit < SSS_KANN_BIBLIOTHEK || fähigkeit > SSS_KANN_BÜNDEL)
    {
        lauf->backend_falsch = true;
        return;
    }
    lauf->erweiterung->kann |= 1U << fähigkeit;
}

static void
erw_kann_befehl(SSS_lauf_t* lauf, uint32_t art)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    if (art == 0 || art >= SPF_ERWEITERUNG_BEFEHLE)
    {
        lauf->backend_falsch = true;
        return;
    }
    lauf->erweiterung->befehle[art] = 1;
}

// --- IR lesen ------------------------------------------------------------------------------------

static SPF_ir_routine_t*
erw_ir_routine(const SSS_lauf_t* lauf, int64_t nummer)
{
    ERW_bau_t* bau = lauf->bau;
    return bau != NULL && nummer >= 0 && (n64)nummer < bis_sf_anzahl(&bau->modul->routinen) &&
            (bau->erreichbar == NULL || bau->erreichbar[nummer])
        ? bis_sf_element(&bau->modul->routinen, (n64)nummer) : NULL;
}

static SPF_ir_block_t*
erw_ir_block(const SSS_lauf_t* lauf, int64_t routine, int64_t block)
{
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    return r != NULL && block >= 0 && (n64)block < bis_sf_anzahl(&r->blöcke) ? bis_sf_element(&r->blöcke, (n64)block) : NULL;
}

static SPF_ir_anweisung_t*
erw_ir_anweisung(const SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index)
{
    SPF_ir_block_t* b = erw_ir_block(lauf, routine, block);
    return b != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&b->anweisungen)
        ? bis_sf_element(&b->anweisungen, (n64)index) : NULL;
}

static void
erw_programm(SSS_lauf_t* lauf, SSS_programm_t* erg)
{
    if (erg == NULL)
    {
        return;
    }
    *erg = (SSS_programm_t){ .start = -1, .vorbereitung = -1 };
    if (lauf->bau == NULL)
    {
        return;
    }
    const SPF_ir_modul_t* m = lauf->bau->modul;
    const SPF_backend_auftrag_t* auftrag = lauf->bau->auftrag;
    *erg = (SSS_programm_t){
        .routinen = (int64_t)bis_sf_anzahl(&m->routinen),
        .globale = (int64_t)bis_sf_anzahl(&m->globale),
        .vtables = (int64_t)bis_sf_anzahl(&m->vtables),
        .texte = (int64_t)bis_sf_anzahl(&m->texte),
        .bibliotheken = (int64_t)bis_sf_anzahl(&m->bibliotheken),
        .start = erw_ir_routine(lauf, auftrag->start) != NULL ? auftrag->start : -1,
        .vorbereitung = erw_ir_routine(lauf, m->init_routine_id) != NULL ? m->init_routine_id : -1,
        .umgebung_bytes = m->umgebung_größe > 0 ? m->umgebung_größe : 64,
        .ziel = auftrag->ziel,
        .prüft_überlauf = m->sicherheits_modus == SPF_SICHERHEIT_DEBUG || m->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER,
        .als_bibliothek = auftrag->bib,
        .inspektion = m->inspektion,
    };
}

static uint32_t
erw_routine(SSS_lauf_t* lauf, int64_t routine, SSS_routine_t* erg)
{
    const SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    if (r == NULL || erg == NULL)
    {
        return 0;
    }
    n64 bibliotheken = bis_sf_anzahl(&lauf->bau->modul->bibliotheken);
    *erg = (SSS_routine_t){
        .name = erw_text(r->name),
        .symbol = erw_text(r->ist_fremd ? r->fremd_symbol : r->ist_export ? r->export_symbol : bis_text("")),
        .merkmale = (r->ist_fremd ? SSS_ROUTINE_FREMD : 0U) | (r->ist_c_variadisch ? SSS_ROUTINE_VARIADISCH : 0U) |
            (r->ist_c_zeiger ? SSS_ROUTINE_ZEIGER : 0U) | (r->ist_export ? SSS_ROUTINE_EXPORT : 0U) |
            (r->rückgabe_ist_nische ? SSS_ROUTINE_RÜCKGABE_NISCHE : 0U),
        .rückgabe = erw_ir_typ(r->rückgabe_typ),
        .rückgabe_bytes = r->ist_fremd ? 0 : r->rückgabe_bytes,
        .parameter = (int64_t)bis_sf_anzahl(&r->parameter_typen),
        .rückgaben = (int64_t)bis_sf_anzahl(&r->rückgabe_typen),
        .blöcke = (int64_t)bis_sf_anzahl(&r->blöcke),
        .werte = (int64_t)bis_sf_anzahl(&r->wert_typen),
        .bibliothek = r->ist_fremd && r->fremd_bibliothek >= 0 && (n64)r->fremd_bibliothek < bibliotheken
            ? r->fremd_bibliothek : -1,
        .register1 = r->fremd_rückgabe_anzahl > 0 ? r->fremd_rückgabe_klassen[0] : 0U,
        .register2 = r->fremd_rückgabe_anzahl > 1 ? r->fremd_rückgabe_klassen[1] : 0U,
    };
    return 1;
}

static uint32_t
erw_parameter_typ(SSS_lauf_t* lauf, int64_t routine, int64_t index)
{
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    return r != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&r->parameter_typen)
        ? erw_ir_typ(bis_sf_wert(&r->parameter_typen, (n64)index)) : 0;
}

static uint32_t
erw_parameter_merkmale(SSS_lauf_t* lauf, int64_t routine, int64_t index)
{
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    if (r == NULL || index < 0)
    {
        return 0;
    }
    w32 nische = (n64)index < bis_sf_anzahl(&r->parameter_nische) && bis_sf_wert(&r->parameter_nische, (n64)index);
    w32 stapel = (n64)index < bis_sf_anzahl(&r->parameter_stapel) && bis_sf_wert(&r->parameter_stapel, (n64)index);
    return (nische ? SSS_PARAMETER_NISCHE : 0U) | (stapel ? SSS_PARAMETER_STAPEL : 0U);
}

static uint32_t
erw_rückgabe_typ(SSS_lauf_t* lauf, int64_t routine, int64_t index)
{
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    return r != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&r->rückgabe_typen)
        ? erw_ir_typ(bis_sf_wert(&r->rückgabe_typen, (n64)index)) : 0;
}

static uint32_t
erw_wert_typ(SSS_lauf_t* lauf, int64_t routine, int64_t wert)
{
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    return r != NULL && wert >= 0 && (n64)wert < bis_sf_anzahl(&r->wert_typen)
        ? erw_ir_typ(bis_sf_wert(&r->wert_typen, (n64)wert)) : 0;
}

static int64_t
erw_befehlszahl(SSS_lauf_t* lauf, int64_t routine, int64_t block)
{
    SPF_ir_block_t* b = erw_ir_block(lauf, routine, block);
    return b != NULL ? (int64_t)bis_sf_anzahl(&b->anweisungen) : 0;
}

static int64_t
erw_blockparameter(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index)
{
    SPF_ir_block_t* b = erw_ir_block(lauf, routine, block);
    return b != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&b->parameter) ? bis_sf_wert(&b->parameter, (n64)index) : -1;
}

static uint32_t
erw_befehl(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, SSS_befehl_t* erg)
{
    const SPF_ir_anweisung_t* a = erw_ir_anweisung(lauf, routine, block, index);
    if (a == NULL || erg == NULL)
    {
        return 0;
    }
    w32 springt = a->op == SPF_IR_OP_SPRUNG || a->op == SPF_IR_OP_VERZWEIGUNG;
    w32 verzweigt = a->op == SPF_IR_OP_VERZWEIGUNG;
    // Hier steht ein innerer Typ in der Zahl
    w32 zahl_ist_typ = a->op == SPF_IR_OP_WANDELN;
    *erg = (SSS_befehl_t){
        .art = erw_ir_befehl(a->op),
        .typ = erw_ir_typ(a->typ),
        .ziel = a->ziel >= 0 ? a->ziel : -1,
        .links = a->op1 >= 0 ? a->op1 : -1,
        .rechts = a->op2 >= 0 ? a->op2 : -1,
        .zahl = zahl_ist_typ ? (int64_t)erw_ir_typ((SPF_ir_typ_e)a->ganz_wert) : a->ganz_wert,
        .hoch = a->ganz_hoch,
        .dezimal = a->dezimal_wert,
        .dann_block = springt ? a->block_dann : -1,
        .sonst_block = verzweigt ? a->block_sonst : -1,
        .argumente = a->arg_anzahl,
        .sonst_argumente = verzweigt ? a->sonst_arg_anzahl : 0,
        .panik_routine = a->panik_routine > 0 ? a->panik_routine - 1 : -1,
    };
    return 1;
}

static int64_t
erw_argument(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, int64_t k)
{
    const SPF_ir_anweisung_t* a = erw_ir_anweisung(lauf, routine, block, index);
    if (a == NULL || k < 0)
    {
        return -1;
    }
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    int64_t stelle = (int64_t)a->arg_start + k;
    if (k >= a->arg_anzahl)
    {
        k -= a->arg_anzahl;
        if (a->op != SPF_IR_OP_VERZWEIGUNG || k >= a->sonst_arg_anzahl)
        {
            return -1;
        }
        stelle = (int64_t)a->sonst_arg_start + k;
    }
    return stelle >= 0 && (n64)stelle < bis_sf_anzahl(&r->aufruf_argumente)
        ? bis_sf_wert(&r->aufruf_argumente, (n64)stelle) : -1;
}

static SPF_spanne_t
erw_ir_spanne(const SPF_ir_modul_t* modul, SPF_ir_ort_t ort)
{
    SPF_spanne_t erg = {0};
    if (ort.quelle > 0 && (n64)ort.quelle <= bis_sf_anzahl(&modul->quellen))
    {
        const SPF_ir_quelle_t* q = bis_sf_element(&modul->quellen, (n64)ort.quelle - 1);
        erg.von = (SPF_stelle_t){ .quelle = q->verweis, .versatz = ort.versatz };
        erg.bis.versatz = ort.versatz + 1;
    }
    return erg;
}

static SPF_spanne_t
erw_befehl_spanne(const SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index)
{
    const SPF_ir_anweisung_t* a = erw_ir_anweisung(lauf, routine, block, index);
    const SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    SPF_ir_ort_t ort = a != NULL && a->ort.quelle > 0 ? a->ort : r != NULL ? r->ort : (SPF_ir_ort_t){0};
    return lauf->bau != NULL ? erw_ir_spanne(lauf->bau->modul, ort) : (SPF_spanne_t){0};
}

static void
erw_befehl_stelle(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, SSS_stelle_t* erg)
{
    if (erg == NULL)
    {
        return;
    }
    *erg = (SSS_stelle_t){ .datei = erw_text(bis_text("")) };
    SPF_spanne_t spanne = erw_befehl_spanne(lauf, routine, block, index);
    if (spf_stelle_text(&spanne.von).daten != NULL)
    {
        erw_stelle_schreiben(&spanne, erg);
    }
}

static uint32_t
erw_global(SSS_lauf_t* lauf, int64_t index, SSS_global_t* erg)
{
    if (lauf->bau == NULL || erg == NULL || index < 0 || (n64)index >= bis_sf_anzahl(&lauf->bau->modul->globale))
    {
        return 0;
    }
    const SPF_ir_global_t* g = bis_sf_element(&lauf->bau->modul->globale, (n64)index);
    *erg = (SSS_global_t){
        .name = erw_text(g->name),
        .bytes = g->byte_größe > 0 ? g->byte_größe : 8,
        .ausrichtung = g->ausrichtung > 0 ? g->ausrichtung : 8,
    };
    return 1;
}

static SPF_ir_vtable_t*
erw_ir_vtable(const SSS_lauf_t* lauf, int64_t index)
{
    return lauf->bau != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&lauf->bau->modul->vtables)
        ? bis_sf_element(&lauf->bau->modul->vtables, (n64)index) : NULL;
}

static int64_t
erw_vtable_länge(SSS_lauf_t* lauf, int64_t vtable)
{
    const SPF_ir_vtable_t* v = erw_ir_vtable(lauf, vtable);
    return v != NULL ? (int64_t)(bis_sf_anzahl(&v->methoden_ids) + bis_sf_anzahl(&v->ober_ids)) : 0;
}

static int64_t
erw_vtable_routine(SSS_lauf_t* lauf, int64_t vtable, int64_t index)
{
    SPF_ir_vtable_t* v = erw_ir_vtable(lauf, vtable);
    if (v == NULL || index < 0 || (n64)index >= bis_sf_anzahl(&v->methoden_ids))
    {
        return -1;
    }
    g32 id = bis_sf_wert(&v->methoden_ids, (n64)index);
    return erw_ir_routine(lauf, id) != NULL ? id : -1;
}

static int64_t
erw_vtable_tafel(SSS_lauf_t* lauf, int64_t vtable, int64_t index)
{
    SPF_ir_vtable_t* v = erw_ir_vtable(lauf, vtable);
    int64_t ober = v != NULL ? index - (int64_t)bis_sf_anzahl(&v->methoden_ids) : -1;
    return ober >= 0 && (n64)ober < bis_sf_anzahl(&v->ober_ids) ? bis_sf_wert(&v->ober_ids, (n64)ober) : -1;
}

static SSS_text_t
erw_festtext(SSS_lauf_t* lauf, int64_t index)
{
    return erw_text(lauf->bau != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&lauf->bau->modul->texte)
        ? bis_sf_wert(&lauf->bau->modul->texte, (n64)index) : bis_text(""));
}

static SSS_text_t
erw_bibliothek(SSS_lauf_t* lauf, int64_t index)
{
    return erw_text(lauf->bau != NULL && index >= 0 && (n64)index < bis_sf_anzahl(&lauf->bau->modul->bibliotheken)
        ? bis_sf_element(&lauf->bau->modul->bibliotheken, (n64)index)->name : bis_text(""));
}

static SSS_text_t
erw_ausgabepfad(SSS_lauf_t* lauf)
{
    return erw_text(lauf->bau != NULL ? lauf->bau->auftrag->ausgabe : bis_text(""));
}

static void
erw_ausgeben(SSS_lauf_t* lauf, SSS_text_t bytes)
{
    ERW_bau_t* bau = lauf->bau;
    int64_t größe = bytes.größe;
    if (lauf->phase != ERW_PHASE_BACKEND || bytes.daten == NULL || größe <= 0 || bau->voll)
    {
        return;
    }
    if (größe > INT64_MAX / 4 - bau->größe)
    {
        bau->voll = true;
        return;
    }
    if (bau->größe + größe > bau->platz)
    {
        g64 platz = bau->platz * 2 > bau->größe + größe ? bau->platz * 2 : bau->größe + größe;
        platz = platz > 65536 ? platz : 65536;
        char* neu = realloc(bau->ausgabe, (size_t)platz);
        if (neu == NULL)
        {
            bau->voll = true;
            return;
        }
        bau->ausgabe = neu;
        bau->platz = platz;
    }
    memcpy(bau->ausgabe + bau->größe, bytes.daten, (size_t)größe);
    bau->größe += größe;
}

static void
erw_melden_befehl(SSS_lauf_t* lauf, uint32_t schwere, int64_t routine, int64_t block, int64_t index, SSS_text_t text)
{
    if (lauf->bau == NULL)
    {
        return;
    }
    SPF_spanne_t vorher = lauf->hier;
    lauf->hier = erw_befehl_spanne(lauf, routine, block, index);
    erw_melden(lauf, schwere, NULL, text);
    lauf->hier = vorher;
}

// --- Übersetzen ----------------------------------------------------------------------------------

static void
erw_fehlt_melden(SSS_lauf_t* lauf, g64 routine, g64 block, g64 index, const char* was)
{
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    BIS_text_t text = r != NULL
        ? spf_diagnostik_formatieren(sp, "Dem Backend »%s« fehlt %s. Gebraucht in »%.*s«.",
              lauf->erweiterung->name.daten, was, (int)(r->name.größe < 200 ? r->name.größe : 200), r->name.daten)
        : spf_diagnostik_formatieren(sp, "Dem Backend »%s« fehlt %s.", lauf->erweiterung->name.daten, was);
    spf_diagnostik_melden_fehler(sp, lauf->diagnostik, erw_befehl_spanne(lauf, routine, block, index),
        spf_fehler(sp, text, SPF_FEHLER_KENNUNG_ERWEITERUNG));
}

// Was das Programm braucht und das Backend nicht nennt: je Fähigkeit und Befehl eine Meldung, an der ersten Stelle
static w32
erw_fähigkeiten_prüfen(SSS_lauf_t* lauf)
{
    const SPF_erweiterung_t* erw = lauf->erweiterung;
    SPF_ir_modul_t* m = lauf->bau->modul;
    n32 kann = erw->kann;
    n8 befehle[SPF_ERWEITERUNG_BEFEHLE];
    memcpy(befehle, erw->befehle, sizeof(befehle));
    w32 gut = true;
#define FEHLT(FÄHIGKEIT, BLOCK, INDEX, WAS)                    \
    do                                                         \
    {                                                          \
        if ((kann & 1U << (FÄHIGKEIT)) == 0)                   \
        {                                                      \
            erw_fehlt_melden(lauf, (g64)i, BLOCK, INDEX, WAS); \
            kann |= 1U << (FÄHIGKEIT);                         \
            gut = false;                                       \
        }                                                      \
    } while (0)
    for (n64 i = 0; i < bis_sf_anzahl(&m->routinen); ++i)
    {
        SPF_ir_routine_t* r = erw_ir_routine(lauf, (int64_t)i);
        for (n64 b = 0; r != NULL && b < bis_sf_anzahl(&r->blöcke); ++b)
        {
            SPF_ir_block_t* block = bis_sf_element(&r->blöcke, b);
            for (n64 k = 0; k < bis_sf_anzahl(&block->anweisungen); ++k)
            {
                const SPF_ir_anweisung_t* a = bis_sf_element(&block->anweisungen, k);
                SPF_ir_typ_e typen[3] = { a->typ, SPF_IR_TYP_EINHEIT, SPF_IR_TYP_EINHEIT };
                if (a->op1 >= 0) typen[1] = bis_sf_wert(&r->wert_typen, (n64)a->op1);
                if (a->op2 >= 0) typen[2] = bis_sf_wert(&r->wert_typen, (n64)a->op2);
                for (g32 t = 0; t < 3; ++t)
                {
                    if (spf_ir_typ_ist_128(typen[t])) FEHLT(SSS_KANN_GANZ128, (g64)b, (g64)k, "das Rechnen mit 128 Bit");
                    if (spf_ir_typ_ist_bündel(typen[t])) FEHLT(SSS_KANN_BÜNDEL, (g64)b, (g64)k, "das Rechnen mit Bündeln");
                }
                if (a->op == SPF_IR_OP_AUFRUF)
                {
                    SPF_ir_routine_t* ziel = bis_sf_element(&m->routinen, (n64)a->ganz_wert);
                    w32 schablone = ziel->ist_fremd && ziel->fremd_rückgabe_anzahl > 0;
                    for (n64 p = 0; ziel->ist_fremd && p < bis_sf_anzahl(&ziel->parameter_stapel); ++p)
                    {
                        schablone = schablone || bis_sf_wert(&ziel->parameter_stapel, p);
                    }
                    if (ziel->ist_fremd) FEHLT(SSS_KANN_FREMD, (g64)b, (g64)k, "der Aufruf von Routinen aus C");
                    if (schablone) FEHLT(SSS_KANN_FREMD_SCHABLONE, (g64)b, (g64)k, "der Austausch von Schablonen als Wert mit C");
                }
                uint32_t art = erw_ir_befehl(a->op);
                // Ohne Bündel fehlen auch deren Befehle; das eine sagt schon alles
                w32 gesagt = art >= SSS_BEFEHL_KONST_BÜNDEL && (erw->kann & 1U << SSS_KANN_BÜNDEL) == 0;
                if (!befehle[art] && !gesagt)
                {
                    char was[96];
                    snprintf(was, sizeof(was), "der Befehl %s", spf_ir_op_name(a->op));
                    erw_fehlt_melden(lauf, (g64)i, (g64)b, (g64)k, was);
                    befehle[art] = 1;
                    gut = false;
                }
            }
        }
    }
#undef FEHLT
    if (lauf->bau->auftrag->bib && (erw->kann & 1U << SSS_KANN_BIBLIOTHEK) == 0)
    {
        erw_fehlt_melden(lauf, -1, -1, -1, "--bib");
        gut = false;
    }
    if (m->inspektion && (erw->kann & 1U << SSS_KANN_INSPEKTION) == 0)
    {
        erw_fehlt_melden(lauf, -1, -1, -1, "--inspektion");
        gut = false;
    }
    return gut;
}

SPF_erweiterung_t*
spf_erweiterung_backend_laden(SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t* meldung)
{
    BIS_speicher_t* sp = schöpfer->pspeicher;
    SPF_erweiterungen_t* e = schöpfer->erweiterungen;
    name = erw_text_kopieren(sp, name.daten, name.größe);
    if (!erw_name_erlaubt(name))
    {
        *meldung = spf_diagnostik_formatieren(sp, "Unbekanntes Backend '%s': Eingebaut sind vm und x64, eine Erweiterung heißt "
            "nur nach Buchstaben, Ziffern, '_' und '-'.", name.daten);
        return NULL;
    }
    if (e == NULL || e->abgeschaltet)
    {
        *meldung = spf_diagnostik_formatieren(sp, "Unbekanntes Backend '%s': Eingebaut sind vm und x64, und Erweiterungen "
            "sind abgeschaltet.", name.daten);
        return NULL;
    }
    BIS_text_t grund = bis_text("");
    bis_bs_sperre_sperren(&e->sperre);
    SPF_erweiterung_t* erg = erw_bereitstellen(e, sp, name, &grund);
    bis_bs_sperre_entsperren(&e->sperre);
    if (erg == NULL)
    {
        *meldung = spf_diagnostik_formatieren(
            sp, "Unbekanntes Backend '%s': Eingebaut sind vm und x64. %s", name.daten, grund.daten);
        return NULL;
    }
    if (erg->liefert == 0)
    {
        *meldung = spf_diagnostik_formatieren(sp, "Die Erweiterung »%s« ist kein Backend.", name.daten);
        return NULL;
    }
    return erg;
}

w32
spf_erweiterung_übersetzen(
    SPF_schöpfer_t* schöpfer, SPF_erweiterung_t* erweiterung, const SPF_backend_auftrag_t* auftrag, BIS_text_t* ergebnis)
{
    SPF_ir_modul_t* modul = auftrag->modul;
    BIS_speicher_t* sp = schöpfer->pspeicher;
    if (!spf_ir_modul_prüfen(sp, modul, auftrag->diagnostik) ||
        (spf_ir_breite_bündel_teilen(sp, modul, 0, SPF_PROZESSOR_GRUND) &&
         !spf_ir_modul_prüfen(sp, modul, auftrag->diagnostik)))
    {
        return false;
    }
    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    ERW_bau_t bau = {
        .auftrag = auftrag,
        .modul = modul,
        .erreichbar = spf_ir_laufzeit_routinen(sp, modul, auftrag->start),
    };
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_BACKEND,
        .speicher = &speicher,
        .schöpfer = schöpfer,
        .erweiterung = erweiterung,
        .diagnostik = auftrag->diagnostik,
        .bau = &bau,
    };
    w32 gut = erw_fähigkeiten_prüfen(&lauf);
    if (gut)
    {
        erw_betreten(schöpfer->erweiterungen);
        erweiterung->Übersetzen(&erw_ersteller, &lauf);
        erw_verlassen(schöpfer->erweiterungen);
        gut = !spf_diagnostik_hat_fehler(*auftrag->diagnostik);
        // Ein leeres Ergebnis ohne Meldung ist ein Fehler der Erweiterung, außer bei »--check«
        if (gut && (bau.voll || (bau.größe == 0 && auftrag->ausgabe.größe > 0)))
        {
            erw_melden_text(&lauf, (SPF_spanne_t){0}, bau.voll ? "Das Ergebnis des Backends »%s« passt nicht in den Speicher."
                                                              : "Das Backend »%s« hat nichts ausgegeben.");
            gut = false;
        }
    }
    if (gut)
    {
        *ergebnis = (BIS_text_t){ .daten = sp->Anfordern(sp, bau.größe + 1), .größe = bau.größe };
        if (bau.größe > 0)
        {
            memcpy(ergebnis->daten, bau.ausgabe, (size_t)bau.größe);
        }
    }
    free(bau.ausgabe);
    bis_speicher_arena_zerstören(&speicher);
    return gut;
}
