// Bündel zu 32 Byte in Hälften zu 16 Byte zerlegen (k/bündel.md 6.3; Teil von spf/ir.c). Bis hierher rechnet der
// Zwischencode mit der vollen Breite. Danach kennt sie nur noch eine Routine mit `#prozessor /Avx2` im nativen Code.
// Was die Hälften liefern, muss Bit für Bit dasselbe sein wie der breite Befehl: Beide Wege stehen in x64_vektor.c
// und hier, und t/stdlib/bündel_breit.sss vergleicht sie.

typedef struct IR_teiler_t
{
    BIS_speicher_t* speicher;
    SPF_ir_modul_t* modul;
    SPF_ir_routine_t* r;
    w32 behalten;        // nur die Signatur und die Aufrufe zerlegen
    g32 anzahl;          // Werte vor dem Zerlegen
    n8* breit;           // je Wert: ein Bündel zu 32 Byte
    g32* halb[2];        // je breitem Wert seine Hälften
    g32* kopie_von;      // KOPIE eines breiten Werts und HÄLFTE stehen für ihre Quelle, sonst UNGÜLTIG
    n8* nummer;          // welche Hälfte HÄLFTE meint
    g32* parameter;      // alte Nummer eines Parameters -> neue
    n32 breite_ergebnisse; // des letzten Aufrufs
    BIS_SegmentFeld(SPF_ir_anweisung_t) aus; // des laufenden Blocks
} IR_teiler_t;

static g32
ir_teiler_emit(IR_teiler_t* t, SPF_ir_anweisung_t a)
{
    bis_sf_hinzufügen(t->speicher, &t->aus, a);
    return a.ziel;
}

// `a` als neuer Wert vom Typ `typ`
static g32
ir_teiler_wert(IR_teiler_t* t, SPF_ir_anweisung_t a, SPF_ir_typ_e typ)
{
    a.typ = typ;
    a.ziel = spf_ir_wert_neu(t->speicher, t->r, typ);
    return ir_teiler_emit(t, a);
}

static g32
ir_teiler_rechnen(IR_teiler_t* t, SPF_ir_ort_t ort, SPF_ir_op_e op, SPF_ir_typ_e typ, g32 a, g32 b)
{
    return ir_teiler_wert(t, (SPF_ir_anweisung_t){ .op = op, .op1 = a, .op2 = b, .ort = ort }, typ);
}

static g32
ir_teiler_konst(IR_teiler_t* t, SPF_ir_ort_t ort, SPF_ir_typ_e typ, g64 zahl)
{
    return ir_teiler_wert(t, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_KONST_GANZ, .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG, .ganz_wert = zahl, .ort = ort }, typ);
}

static w32
ir_teiler_ist_breit(const IR_teiler_t* t, g32 wert)
{
    return wert >= 0 && wert < t->anzahl && t->breit[wert];
}

static g32 ir_teiler_schmal(IR_teiler_t* t, SPF_ir_ort_t ort, g32 wert);

static g32
ir_teiler_hälfte(IR_teiler_t* t, SPF_ir_ort_t ort, g32 wert, g32 nummer)
{
    if (t->behalten)
    {
        SPF_ir_typ_e typ = spf_ir_typ_hälfte(bis_sf_wert(&t->r->wert_typen, (n64)wert));
        return ir_teiler_wert(t, (SPF_ir_anweisung_t){
            .op = SPF_IR_OP_BÜNDEL_HÄLFTE, .op1 = wert, .op2 = SPF_IR_WERT_UNGÜLTIG, .ganz_wert = nummer, .ort = ort }, typ);
    }
    while (t->kopie_von[wert] != SPF_IR_WERT_UNGÜLTIG)
    {
        wert = t->kopie_von[wert];
    }
    return ir_teiler_schmal(t, ort, t->halb[nummer][wert]);
}

// Wofür ein Operand steht, der kein Bündel zu 32 Byte ist
static g32
ir_teiler_schmal(IR_teiler_t* t, SPF_ir_ort_t ort, g32 wert)
{
    if (t->behalten || wert < 0 || wert >= t->anzahl || t->breit[wert] || t->kopie_von[wert] == SPF_IR_WERT_UNGÜLTIG)
    {
        return wert;
    }
    return ir_teiler_hälfte(t, ort, t->kopie_von[wert], t->nummer[wert]);
}

// Legt die Werte eines Arguments ab: zwei Hälften oder eines
static g32
ir_teiler_argument(IR_teiler_t* t, SPF_ir_ort_t ort, g32 wert, g32 aus[2])
{
    if (!ir_teiler_ist_breit(t, wert))
    {
        aus[0] = ir_teiler_schmal(t, ort, wert);
        return 1;
    }
    aus[0] = ir_teiler_hälfte(t, ort, wert, 0);
    aus[1] = ir_teiler_hälfte(t, ort, wert, 1);
    return 2;
}

// Eine Argumentliste mit Hälften statt breiter Werte
static void
ir_teiler_argumente(IR_teiler_t* t, SPF_ir_ort_t ort, g32* start, g32* anzahl)
{
    if (*anzahl <= 0)
    {
        return;
    }
    g32* neu = t->speicher->Anfordern(t->speicher, (g64)*anzahl * 2 * (g64)sizeof(g32));
    g32 n = 0;
    for (g32 k = 0; k < *anzahl; ++k)
    {
        n += ir_teiler_argument(t, ort, bis_sf_wert(&t->r->aufruf_argumente, (n64)(*start + k)), neu + n);
    }
    *start = (g32)bis_sf_anzahl(&t->r->aufruf_argumente);
    *anzahl = n;
    for (g32 k = 0; k < n; ++k)
    {
        bis_sf_hinzufügen(t->speicher, &t->r->aufruf_argumente, neu[k]);
    }
}

// Welche Ergebnisse der Aufruf `a` in der Signatur des Quelltexts als Bündel zu 32 Byte liefert
static n32
ir_teiler_ergebnisse(const SPF_ir_modul_t* modul, const SPF_ir_anweisung_t* a)
{
    if (a->op == SPF_IR_OP_AUFRUF_INDIREKT)
    {
        return a->breite_ergebnisse;
    }
    if (a->op != SPF_IR_OP_AUFRUF || a->ganz_wert < 0 || (n64)a->ganz_wert >= bis_sf_anzahl(&modul->routinen))
    {
        return 0;
    }
    const SPF_ir_routine_t* ziel = bis_sf_element(&modul->routinen, (n64)a->ganz_wert);
    n64 anzahl = ziel->ganz != NULL ? bis_sf_anzahl(&ziel->ganz->rückgabe_typen) : bis_sf_anzahl(&ziel->rückgabe_typen);
    if (anzahl <= 1)
    {
        return spf_ir_typ_ist_breites_bündel(ziel->ganz != NULL ? ziel->ganz->rückgabe_typ : ziel->rückgabe_typ) ? 1 : 0;
    }
    n32 erg = 0;
    for (n64 k = 0; k < anzahl && k < 32; ++k)
    {
        SPF_ir_typ_e typ = ziel->ganz != NULL
            ? bis_sf_wert(&ziel->ganz->rückgabe_typen, k) : bis_sf_wert(&ziel->rückgabe_typen, k);
        erg |= spf_ir_typ_ist_breites_bündel(typ) ? (n32)1 << k : 0;
    }
    return erg;
}

static g64
ir_teiler_ergebnis_nummer(n32 breite, g64 nummer)
{
    g64 erg = nummer;
    for (g64 k = 0; k < nummer && k < 32; ++k)
    {
        erg += (breite >> k) & 1U;
    }
    return erg;
}

// Ein Wert, der in zwei Hälften ankommt: Parameter und Ergebnisse
static void
ir_teiler_empfangen(IR_teiler_t* t, SPF_ir_anweisung_t unten, SPF_ir_anweisung_t oben, g32 ziel, SPF_ir_typ_e typ)
{
    unten.typ = oben.typ = spf_ir_typ_hälfte(typ);
    if (!t->behalten)
    {
        unten.ziel = t->halb[0][ziel];
        oben.ziel = t->halb[1][ziel];
        ir_teiler_emit(t, unten);
        ir_teiler_emit(t, oben);
        return;
    }
    g32 u = ir_teiler_wert(t, unten, unten.typ);
    g32 o = ir_teiler_wert(t, oben, oben.typ);
    ir_teiler_emit(t, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_BÜNDEL_FÜGEN, .typ = typ, .ziel = ziel, .op1 = u, .op2 = o, .ort = unten.ort });
}

// Signatur und Aufrufe; false: `a` ist etwas anderes
static w32
ir_teiler_übergabe(IR_teiler_t* t, SPF_ir_anweisung_t a)
{
    w32 breit = ir_teiler_ist_breit(t, a.ziel);
    switch (a.op)
    {
        case SPF_IR_OP_PARAMETER:
        {
            a.ganz_wert = t->parameter != NULL ? t->parameter[a.ganz_wert] : a.ganz_wert;
            SPF_ir_anweisung_t oben = a;
            oben.ganz_wert += 1;
            if (breit) ir_teiler_empfangen(t, a, oben, a.ziel, a.typ);
            else       ir_teiler_emit(t, a);
            return true;
        }
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_AUFRUF_INDIREKT:
        {
            t->breite_ergebnisse = t->r->aufrufe_geteilt ? 0 : ir_teiler_ergebnisse(t->modul, &a);
            a.breite_ergebnisse = 0;
            a.op1 = ir_teiler_schmal(t, a.ort, a.op1);
            ir_teiler_argumente(t, a.ort, &a.arg_start, &a.arg_anzahl);
            if (!breit)
            {
                a.typ = spf_ir_typ_hälfte(a.typ);
                ir_teiler_emit(t, a);
                return true;
            }
            SPF_ir_anweisung_t oben = {
                .op = SPF_IR_OP_ERGEBNIS, .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG, .ganz_wert = 1, .ort = a.ort };
            ir_teiler_empfangen(t, a, oben, a.ziel, a.typ);
            return true;
        }
        case SPF_IR_OP_ERGEBNIS:
        {
            a.ganz_wert = ir_teiler_ergebnis_nummer(t->breite_ergebnisse, a.ganz_wert);
            SPF_ir_anweisung_t oben = a;
            oben.ganz_wert += 1;
            if (breit) ir_teiler_empfangen(t, a, oben, a.ziel, a.typ);
            else       ir_teiler_emit(t, a);
            return true;
        }
        case SPF_IR_OP_RÜCKGABE:
            if (a.arg_anzahl == 0 && ir_teiler_ist_breit(t, a.op1))
            {
                a.arg_start = (g32)bis_sf_anzahl(&t->r->aufruf_argumente);
                a.arg_anzahl = 1;
                bis_sf_hinzufügen(t->speicher, &t->r->aufruf_argumente, a.op1);
            }
            ir_teiler_argumente(t, a.ort, &a.arg_start, &a.arg_anzahl);
            a.op1 = a.arg_anzahl > 0
                ? bis_sf_wert(&t->r->aufruf_argumente, (n64)a.arg_start) : ir_teiler_schmal(t, a.ort, a.op1);
            ir_teiler_emit(t, a);
            return true;
        default:
            return false;
    }
}

// Eine Frage an eine breite Maske aus den Antworten der Hälften
static void
ir_teiler_bits(IR_teiler_t* t, SPF_ir_anweisung_t a)
{
    g32 bahnen = spf_ir_typ_bahnen(bis_sf_wert(&t->r->wert_typen, (n64)a.op1)) / 2;
    g32 teil[2];
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_anweisung_t h = a;
        h.op1 = ir_teiler_hälfte(t, a.ort, a.op1, i);
        teil[i] = ir_teiler_wert(t, h, a.typ);
    }
    if (a.ganz_wert == SPF_BÜNDEL_BITS)
    {
        teil[1] = ir_teiler_rechnen(
            t, a.ort, SPF_IR_OP_SCHIEBEN_LINKS, a.typ, teil[1], ir_teiler_konst(t, a.ort, SPF_IR_TYP_N64, bahnen));
    }
    else if (a.ganz_wert == SPF_BÜNDEL_ERSTE)
    {
        // Nur ohne Treffer unten ist die erste Antwort `bahnen`, und nur dann zählt die zweite
        g32 stufe = bahnen == 16 ? 4 : bahnen == 8 ? 3 : bahnen == 4 ? 2 : 1;
        g32 leer = ir_teiler_rechnen(
            t, a.ort, SPF_IR_OP_SCHIEBEN_RECHTS, a.typ, teil[0], ir_teiler_konst(t, a.ort, SPF_IR_TYP_N64, stufe));
        teil[1] = ir_teiler_rechnen(t, a.ort, SPF_IR_OP_MUL_UMBRUCH, a.typ, leer, teil[1]);
    }
    a.op = a.ganz_wert == SPF_BÜNDEL_BITS ? SPF_IR_OP_BIT_ODER : SPF_IR_OP_ADD_UMBRUCH;
    a.op1 = teil[0];
    a.op2 = teil[1];
    a.ganz_wert = 0;
    ir_teiler_emit(t, a);
}

// BÜNDEL_RECHNEN, wo die Bedeutung über die Grenze der Hälften reicht; false: jede Hälfte rechnet für sich
static w32
ir_teiler_quer_rechnen(IR_teiler_t* t, SPF_ir_anweisung_t a)
{
    SPF_bündel_rechnung_e rechnung = (SPF_bündel_rechnung_e)a.ganz_wert;
    w32 oben = rechnung == SPF_BÜNDEL_VERZAHNEN_OBEN || rechnung == SPF_BÜNDEL_ERWEITERN_OBEN;
    w32 verzahnen = oben ? rechnung == SPF_BÜNDEL_VERZAHNEN_OBEN : rechnung == SPF_BÜNDEL_VERZAHNEN_UNTEN;
    w32 erweitern = oben ? rechnung == SPF_BÜNDEL_ERWEITERN_OBEN : rechnung == SPF_BÜNDEL_ERWEITERN_UNTEN;
    if (!verzahnen && !erweitern && rechnung != SPF_BÜNDEL_VERENGEN)
    {
        return false;
    }
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_anweisung_t h = a;
        h.typ = spf_ir_typ_hälfte(a.typ);
        h.ziel = t->halb[i][a.ziel];
        if (rechnung == SPF_BÜNDEL_VERENGEN)
        {
            h.op1 = ir_teiler_hälfte(t, a.ort, i == 0 ? a.op1 : a.op2, 0);
            h.op2 = ir_teiler_hälfte(t, a.ort, i == 0 ? a.op1 : a.op2, 1);
        }
        else
        {
            h.op1 = ir_teiler_hälfte(t, a.ort, a.op1, oben);
            h.op2 = verzahnen ? ir_teiler_hälfte(t, a.ort, a.op2, oben) : a.op2;
            h.ganz_wert = verzahnen ? (i == 0 ? SPF_BÜNDEL_VERZAHNEN_UNTEN : SPF_BÜNDEL_VERZAHNEN_OBEN)
                : i == 0 ? SPF_BÜNDEL_ERWEITERN_UNTEN : SPF_BÜNDEL_ERWEITERN_OBEN;
        }
        ir_teiler_emit(t, h);
    }
    return true;
}

// Jede Hälfte rechnet für sich
static void
ir_teiler_hälften_rechnen(IR_teiler_t* t, SPF_ir_anweisung_t a)
{
    w32 speicherbefehl = a.op == SPF_IR_OP_LADEN || a.op == SPF_IR_OP_SPEICHERN;
    w32 gleiche_hälften = a.op == SPF_IR_OP_KONST_BÜNDEL || a.op == SPF_IR_OP_BÜNDEL_ALLE;
    g32 adresse = speicherbefehl ? ir_teiler_schmal(t, a.ort, a.op1) : SPF_IR_WERT_UNGÜLTIG;
    for (g32 i = 0; i < (gleiche_hälften ? 1 : 2); ++i)
    {
        SPF_ir_anweisung_t h = a;
        h.typ = spf_ir_typ_hälfte(a.typ);
        h.ziel = a.ziel != SPF_IR_WERT_UNGÜLTIG ? t->halb[i][a.ziel] : a.ziel;
        h.op1 = ir_teiler_ist_breit(t, a.op1) ? ir_teiler_hälfte(t, a.ort, a.op1, i) : ir_teiler_schmal(t, a.ort, a.op1);
        h.op2 = ir_teiler_ist_breit(t, a.op2) ? ir_teiler_hälfte(t, a.ort, a.op2, i) : ir_teiler_schmal(t, a.ort, a.op2);
        if (speicherbefehl && i == 1)
        {
            h.op1 = ir_teiler_wert(t, (SPF_ir_anweisung_t){
                .op = SPF_IR_OP_ADRESSE_VERSATZ, .op1 = adresse, .op2 = SPF_IR_WERT_UNGÜLTIG, .ganz_wert = 16, .ort = a.ort },
                SPF_IR_TYP_ZEIGER);
        }
        if (a.op == SPF_IR_OP_WANDELN)
        {
            h.ganz_wert = (g64)spf_ir_typ_hälfte((SPF_ir_typ_e)a.ganz_wert);
        }
        if (a.op == SPF_IR_OP_BÜNDEL_WÄHLEN)
        {
            g32 sonst = ir_teiler_hälfte(t, a.ort, bis_sf_wert(&t->r->aufruf_argumente, (n64)a.arg_start), i);
            h.arg_start = (g32)bis_sf_anzahl(&t->r->aufruf_argumente);
            bis_sf_hinzufügen(t->speicher, &t->r->aufruf_argumente, sonst);
        }
        ir_teiler_emit(t, h);
    }
}

static void
ir_teiler_anweisung(IR_teiler_t* t, SPF_ir_anweisung_t a)
{
    if (ir_teiler_übergabe(t, a))
    {
        return;
    }
    if (t->behalten)
    {
        ir_teiler_emit(t, a);
        return;
    }
    if (a.op == SPF_IR_OP_BÜNDEL_FÜGEN || a.op == SPF_IR_OP_BÜNDEL_HÄLFTE ||
        (a.op == SPF_IR_OP_KOPIE && ir_teiler_ist_breit(t, a.ziel)))
    {
        return; // steht für seine Quellen
    }
    if (a.op == SPF_IR_OP_BÜNDEL_BITS && ir_teiler_ist_breit(t, a.op1))
    {
        ir_teiler_bits(t, a);
        return;
    }
    if (a.op == SPF_IR_OP_BÜNDEL_RECHNEN && ir_teiler_ist_breit(t, a.ziel) && ir_teiler_quer_rechnen(t, a))
    {
        return;
    }
    if (ir_teiler_ist_breit(t, a.ziel) || (a.op == SPF_IR_OP_SPEICHERN && ir_teiler_ist_breit(t, a.op2)))
    {
        ir_teiler_hälften_rechnen(t, a);
        return;
    }
    a.op1 = ir_teiler_schmal(t, a.ort, a.op1);
    a.op2 = ir_teiler_schmal(t, a.ort, a.op2);
    ir_teiler_argumente(t, a.ort, &a.arg_start, &a.arg_anzahl);
    ir_teiler_argumente(t, a.ort, &a.sonst_arg_start, &a.sonst_arg_anzahl);
    ir_teiler_emit(t, a);
}

// Vor dem Umschreiben: Ein Block kann einen Wert benutzen, dessen Rechnung erst in einem späteren steht
static void
ir_teiler_werte_anlegen(IR_teiler_t* t)
{
    SPF_ir_routine_t* r = t->r;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_BÜNDEL_HÄLFTE)
            {
                t->kopie_von[a->ziel] = a->op1;
                t->nummer[a->ziel] = (n8)a->ganz_wert;
            }
            else if (a->op == SPF_IR_OP_KOPIE && ir_teiler_ist_breit(t, a->ziel))
            {
                t->kopie_von[a->ziel] = a->op1;
            }
            else if (a->op == SPF_IR_OP_BÜNDEL_FÜGEN)
            {
                t->halb[0][a->ziel] = a->op1;
                t->halb[1][a->ziel] = a->op2;
            }
            else if ((a->op == SPF_IR_OP_KONST_BÜNDEL || a->op == SPF_IR_OP_BÜNDEL_ALLE) && ir_teiler_ist_breit(t, a->ziel))
            {
                t->halb[0][a->ziel] = t->halb[1][a->ziel] =
                    spf_ir_wert_neu(t->speicher, r, spf_ir_typ_hälfte(bis_sf_wert(&r->wert_typen, (n64)a->ziel)));
            }
        }
    }
    for (g32 w = 0; w < t->anzahl; ++w)
    {
        for (g32 i = 0; i < 2 && t->breit[w] && t->kopie_von[w] == SPF_IR_WERT_UNGÜLTIG; ++i)
        {
            if (t->halb[i][w] == SPF_IR_WERT_UNGÜLTIG)
            {
                t->halb[i][w] = spf_ir_wert_neu(t->speicher, r, spf_ir_typ_hälfte(bis_sf_wert(&r->wert_typen, (n64)w)));
            }
        }
    }
}

static w32
ir_teiler_signatur_ist_breit(const SPF_ir_routine_t* r)
{
    w32 breit = spf_ir_typ_ist_breites_bündel(r->rückgabe_typ);
    for (n64 k = 0; k < bis_sf_anzahl(&r->rückgabe_typen); ++k)
    {
        breit = breit || spf_ir_typ_ist_breites_bündel(bis_sf_wert(&r->rückgabe_typen, k));
    }
    for (n64 k = 0; k < bis_sf_anzahl(&r->parameter_typen); ++k)
    {
        breit = breit || spf_ir_typ_ist_breites_bündel(bis_sf_wert(&r->parameter_typen, k));
    }
    return breit;
}

// Neue Listen, denn `ganz` behält die alten
static void
ir_teiler_signatur(IR_teiler_t* t)
{
    SPF_ir_routine_t* r = t->r;
    BIS_speicher_t* sp = t->speicher;
    BIS_SegmentFeld(BIS_text_t) namen = {0};
    BIS_SegmentFeld(w32) nische = {0};
    r->ganz = (SPF_ir_signatur_t*)sp->Anfordern(sp, (g64)sizeof(SPF_ir_signatur_t));
    r->ganz->rückgabe_typ = r->rückgabe_typ;
    r->ganz->rückgabe_typen.basis = r->rückgabe_typen.basis;
    r->ganz->parameter_typen.basis = r->parameter_typen.basis;
    bis_sf_init(&r->rückgabe_typen);
    bis_sf_init(&r->parameter_typen);

    n64 rückgaben = bis_sf_anzahl(&r->ganz->rückgabe_typen);
    for (n64 k = 0; k < (rückgaben > 0 ? rückgaben : 1); ++k)
    {
        SPF_ir_typ_e typ = rückgaben > 0 ? bis_sf_wert(&r->ganz->rückgabe_typen, k) : r->ganz->rückgabe_typ;
        for (g32 i = 0; i < (spf_ir_typ_ist_breites_bündel(typ) ? 2 : 1) && typ != SPF_IR_TYP_EINHEIT; ++i)
        {
            bis_sf_hinzufügen(sp, &r->rückgabe_typen, spf_ir_typ_hälfte(typ));
        }
    }
    r->rückgabe_typ = spf_ir_typ_hälfte(r->rückgabe_typ);

    n64 parameter = bis_sf_anzahl(&r->ganz->parameter_typen);
    t->parameter = sp->Anfordern(sp, (g64)(parameter + 1) * (g64)sizeof(g32));
    for (n64 p = 0; p < parameter; ++p)
    {
        SPF_ir_typ_e typ = bis_sf_wert(&r->ganz->parameter_typen, p);
        t->parameter[p] = (g32)bis_sf_anzahl(&r->parameter_typen);
        for (g32 i = 0; i < (spf_ir_typ_ist_breites_bündel(typ) ? 2 : 1); ++i)
        {
            bis_sf_hinzufügen(sp, &r->parameter_typen, spf_ir_typ_hälfte(typ));
            bis_sf_hinzufügen(sp, &namen, p < bis_sf_anzahl(&r->parameter_namen) ? bis_sf_wert(&r->parameter_namen, p) : bis_text("p"));
            bis_sf_hinzufügen(sp, &nische, p < bis_sf_anzahl(&r->parameter_nische) && bis_sf_wert(&r->parameter_nische, p));
        }
    }
    r->parameter_namen.basis = namen.basis;
    r->parameter_nische.basis = nische.basis;
}

static void
ir_teiler_routine(IR_teiler_t* t)
{
    SPF_ir_routine_t* r = t->r;
    BIS_speicher_t* sp = t->speicher;
    if (r->ganz == NULL && ir_teiler_signatur_ist_breit(r))
    {
        ir_teiler_signatur(t);
    }
    n64 platz = (n64)t->anzahl + 1;
    t->breit = sp->Anfordern(sp, (g64)platz);
    t->nummer = sp->Anfordern(sp, (g64)platz);
    t->kopie_von = sp->Anfordern(sp, (g64)(platz * sizeof(g32)));
    t->halb[0] = sp->Anfordern(sp, (g64)(platz * sizeof(g32)));
    t->halb[1] = sp->Anfordern(sp, (g64)(platz * sizeof(g32)));
    for (g32 w = 0; w < t->anzahl; ++w)
    {
        t->breit[w] = spf_ir_typ_ist_breites_bündel(bis_sf_wert(&r->wert_typen, (n64)w)) != 0;
        t->nummer[w] = 0;
        t->kopie_von[w] = t->halb[0][w] = t->halb[1][w] = SPF_IR_WERT_UNGÜLTIG;
    }
    if (!t->behalten)
    {
        ir_teiler_werte_anlegen(t);
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        BIS_SegmentFeld(g32) parameter = {0};
        for (n64 p = 0; p < bis_sf_anzahl(&b->parameter) && !t->behalten; ++p)
        {
            g32 wert = bis_sf_wert(&b->parameter, p);
            bis_sf_hinzufügen(sp, &parameter, t->breit[wert] ? t->halb[0][wert] : wert);
            if (t->breit[wert])
            {
                bis_sf_hinzufügen(sp, &parameter, t->halb[1][wert]);
            }
        }
        if (!t->behalten)
        {
            b->parameter.basis = parameter.basis;
        }
        bis_sf_init(&t->aus);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            ir_teiler_anweisung(t, bis_sf_wert(&b->anweisungen, ai));
        }
        b->anweisungen.basis = t->aus.basis;
    }
    r->aufrufe_geteilt = true;
    for (g32 w = 0; w < t->anzahl && !t->behalten; ++w)
    {
        // Die alten Nummern rechnet niemand mehr aus
        SPF_ir_typ_e* typ = bis_sf_element(&r->wert_typen, (n64)w);
        *typ = spf_ir_typ_hälfte(*typ);
    }
}

static w32
ir_teiler_liest(const SPF_ir_routine_t* r, const SPF_ir_anweisung_t* a, const n8* gesucht)
{
    w32 erg = (a->op1 >= 0 && gesucht[a->op1]) || (a->op2 >= 0 && gesucht[a->op2]);
    for (g32 k = 0; k < a->arg_anzahl && !erg; ++k)
    {
        g32 w = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
        erg = w >= 0 && gesucht[w];
    }
    for (g32 k = 0; a->op == SPF_IR_OP_VERZWEIGUNG && k < a->sonst_arg_anzahl && !erg; ++k)
    {
        g32 w = bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k));
        erg = w >= 0 && gesucht[w];
    }
    return erg;
}

// Fragt der erste Block einer gekennzeichneten Routine nach dem Prozessor, darf davor kein Befehl stehen, den ein
// anderer Prozessor nicht kennt: Statt der Meldung käme sonst ein Absturz. Breite Parameter werden aber gleich am
// Anfang gefügt und gespeichert. Das zieht in den Block um, der nur nach einem Ja läuft
static void
ir_teiler_frage_vorziehen(BIS_speicher_t* sp, SPF_ir_routine_t* r)
{
    SPF_ir_block_t* erster = bis_sf_element(&r->blöcke, 0);
    n64 anzahl = bis_sf_anzahl(&erster->anweisungen);
    const SPF_ir_anweisung_t* schluss = anzahl > 0 ? bis_sf_letztes(&erster->anweisungen) : NULL;
    if (schluss == NULL || schluss->op != SPF_IR_OP_VERZWEIGUNG || schluss->block_dann == schluss->block_sonst)
    {
        return;
    }
    SPF_ir_block_t* weiter = bis_sf_element(&r->blöcke, (n64)schluss->block_dann);
    const SPF_ir_block_t* fehlt = bis_sf_element(&r->blöcke, (n64)schluss->block_sonst);
    w32 geht = bis_sf_anzahl(&weiter->vorgänger) == 1 && bis_sf_anzahl(&weiter->parameter) == 0;
    w32 gefragt = false;
    n8* zieht_um = sp->Anfordern(sp, (g64)r->nächste_wert_id + 1);
    memset(zieht_um, 0, (size_t)r->nächste_wert_id + 1);
    BIS_SegmentFeld(SPF_ir_anweisung_t) bleibt = {0};
    BIS_SegmentFeld(SPF_ir_anweisung_t) später = {0};
    for (n64 i = 0; i < anzahl; ++i)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&erster->anweisungen, i);
        w32 frage = a->op == SPF_IR_OP_PROZESSOR_KANN && a->ganz_hoch == 1 && a->ziel == schluss->op1;
        gefragt = gefragt || frage;
        w32 hier = frage || a == schluss || a->op == SPF_IR_OP_PARAMETER || a->op == SPF_IR_OP_ALLOKA ||
                   a->op == SPF_IR_OP_KONST_GANZ || a->op == SPF_IR_OP_KONST_TEXT || a->op == SPF_IR_OP_KONST_BOOL;
        if (hier)
        {
            geht = geht && !ir_teiler_liest(r, a, zieht_um);
            bis_sf_hinzufügen(sp, &bleibt, *a);
            continue;
        }
        if (a->ziel >= 0)
        {
            zieht_um[a->ziel] = 1;
        }
        bis_sf_hinzufügen(sp, &später, *a);
    }
    geht = geht && bis_sf_letztes(&fehlt->anweisungen)->op == SPF_IR_OP_PANIK;
    for (n64 i = 0; i < bis_sf_anzahl(&fehlt->anweisungen) && geht; ++i)
    {
        geht = !ir_teiler_liest(r, bis_sf_element(&fehlt->anweisungen, i), zieht_um);
    }
    if (!geht || !gefragt || bis_sf_anzahl(&später) == 0)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&weiter->anweisungen); ++i)
    {
        bis_sf_hinzufügen(sp, &später, bis_sf_wert(&weiter->anweisungen, i));
    }
    erster->anweisungen.basis = bleibt.basis;
    weiter->anweisungen.basis = später.basis;
}

w32
spf_ir_breite_bündel_teilen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, n64 ab, SPF_prozessor_stufe_e stufe)
{
    n64 anzahl = bis_sf_anzahl(&modul->routinen);
    w32 breite_rückgabe = false;
    for (n64 ri = 0; ri < anzahl; ++ri)
    {
        const SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        breite_rückgabe = breite_rückgabe || r->ganz != NULL || ir_teiler_signatur_ist_breit(r);
    }
    w32 geteilt = false;
    for (n64 ri = ab; ri < anzahl; ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        if (r->ist_fremd)
        {
            continue;
        }
        w32 betroffen = ir_teiler_signatur_ist_breit(r);
        for (n64 w = 0; r->hatte_breite_werte && w < bis_sf_anzahl(&r->wert_typen) && !betroffen; ++w)
        {
            betroffen = spf_ir_typ_ist_breites_bündel(bis_sf_wert(&r->wert_typen, w));
        }
        // Ruft sie jemanden mit breiter Rückgabe, verschieben sich die Nummern der übrigen Ergebnisse
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke) && breite_rückgabe && !betroffen && !r->aufrufe_geteilt; ++bi)
        {
            const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen) && !betroffen; ++ai)
            {
                betroffen = ir_teiler_ergebnisse(modul, bis_sf_element(&b->anweisungen, ai)) != 0;
            }
        }
        if (!betroffen)
        {
            continue;
        }
        w32 behalten = stufe != SPF_PROZESSOR_GRUND && r->prozessor != SPF_PROZESSOR_GRUND && r->prozessor <= stufe;
        IR_teiler_t t = { .speicher = speicher, .modul = modul, .r = r, .behalten = behalten, .anzahl = r->nächste_wert_id };
        ir_teiler_routine(&t);
        if (behalten)
        {
            ir_teiler_frage_vorziehen(speicher, r);
        }
        geteilt = true;
    }
    return geteilt;
}

SPF_ir_typ_e
spf_ir_routine_rückgabe(const SPF_ir_routine_t* r)
{
    return r->ganz != NULL ? r->ganz->rückgabe_typ : r->rückgabe_typ;
}

n64
spf_ir_routine_parameter_anzahl(const SPF_ir_routine_t* r)
{
    return r->ganz != NULL ? bis_sf_anzahl(&r->ganz->parameter_typen) : bis_sf_anzahl(&r->parameter_typen);
}

SPF_ir_typ_e
spf_ir_routine_parameter(const SPF_ir_routine_t* r, n64 nummer)
{
    return r->ganz != NULL ? bis_sf_wert(&r->ganz->parameter_typen, nummer) : bis_sf_wert(&r->parameter_typen, nummer);
}
