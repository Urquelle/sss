// Durchläufe aus Erweiterungen: die IR ändern (k/extensions.md 5). Wird von erweiterung.c eingebunden.
//
// Jede Funktion ändert ganz oder gar nicht und nimmt nur, was sich überhaupt darstellen lässt. Ob das Ergebnis
// zusammenpasst, sagt erst der strenge Prüfer nach dem Durchlauf: Zwischendurch darf ein Block kein Ende haben.

#define ERW_DURCHLAUF_ANZAHL (1 << 28) // Werte, Blöcke und Argumente je Routine; darüber lohnt kein Versuch mehr

static void
erw_durchlauf(SSS_lauf_t* lauf, uint32_t zeitpunkt)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    if (zeitpunkt != SSS_VOR_OPTIMIERUNG && zeitpunkt != SSS_NACH_OPTIMIERUNG)
    {
        lauf->durchlauf_falsch = true;
        return;
    }
    lauf->erweiterung->durchlauf |= 1U << zeitpunkt;
}

static BIS_text_t
erw_routine_kurz(const SPF_ir_routine_t* r)
{
    return (BIS_text_t){ .daten = r->name.daten, .größe = r->name.größe < 200 ? r->name.größe : 200 };
}

// Nur die erste: Alles Weitere folgt meist daraus
static void
erw_ablehnen(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, const char* was)
{
    if (lauf->phase != ERW_PHASE_DURCHLAUF || lauf->bau->abgelehnt)
    {
        return;
    }
    lauf->bau->abgelehnt = true;
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    const SPF_ir_routine_t* r = erw_ir_routine(lauf, routine);
    BIS_text_t name = r != NULL ? erw_routine_kurz(r) : bis_text("");
    BIS_text_t ort = r != NULL
        ? spf_diagnostik_formatieren(sp, " in »%.*s«, Block %lld, Befehl %lld", (int)name.größe, name.daten,
              (long long)block, (long long)index)
        : bis_text("");
    spf_diagnostik_melden_fehler(sp, lauf->diagnostik, erw_befehl_spanne(lauf, routine, block, index),
        spf_fehler(sp, spf_diagnostik_formatieren(sp, "Der Durchlauf »%s« verlangt eine Änderung%s, die nicht geht: %s.",
                           lauf->erweiterung->name.daten, ort.daten, was), SPF_FEHLER_KENNUNG_ERWEITERUNG));
}

static SPF_ir_routine_t*
erw_ändern(SSS_lauf_t* lauf, int64_t routine)
{
    SPF_ir_routine_t* r = lauf->phase == ERW_PHASE_DURCHLAUF ? erw_ir_routine(lauf, routine) : NULL;
    if (r == NULL || r->ist_fremd)
    {
        erw_ablehnen(lauf, routine, -1, -1, r == NULL ? "Die Routine gibt es nicht" : "Eine Routine aus C hat keine Befehle");
        return NULL;
    }
    lauf->bau->geändert = true;
    return r;
}

static w32
erw_ir_typ_innen(uint32_t typ, SPF_ir_typ_e* erg)
{
    for (g32 t = SPF_IR_TYP_EINHEIT; t <= SPF_IR_TYP_D64X4; ++t)
    {
        if (erw_ir_typ((SPF_ir_typ_e)t) == typ)
        {
            *erg = (SPF_ir_typ_e)t;
            return true;
        }
    }
    return false;
}

static SPF_ir_op_e
erw_ir_befehl_innen(uint32_t art)
{
    for (g32 op = SPF_IR_OP_UNGÜLTIG + 1; op <= SPF_IR_OP_STAPELVERLAUF; ++op)
    {
        if (erw_ir_befehl((SPF_ir_op_e)op) == art)
        {
            return (SPF_ir_op_e)op;
        }
    }
    return SPF_IR_OP_UNGÜLTIG;
}

static int64_t
erw_neuer_wert(SSS_lauf_t* lauf, int64_t routine, uint32_t typ)
{
    SPF_ir_typ_e innen = SPF_IR_TYP_EINHEIT;
    SPF_ir_routine_t* r = erw_ändern(lauf, routine);
    if (r == NULL)
    {
        return -1;
    }
    if (!erw_ir_typ_innen(typ, &innen) || innen == SPF_IR_TYP_EINHEIT || r->nächste_wert_id >= ERW_DURCHLAUF_ANZAHL)
    {
        erw_ablehnen(lauf, routine, -1, -1, "Einen Wert mit diesem Typ gibt es nicht");
        return -1;
    }
    return spf_ir_wert_neu(lauf->schöpfer->pspeicher, r, innen);
}

static int64_t
erw_neuer_block(SSS_lauf_t* lauf, int64_t routine)
{
    SPF_ir_routine_t* r = erw_ändern(lauf, routine);
    if (r == NULL)
    {
        return -1;
    }
    if (bis_sf_anzahl(&r->blöcke) >= ERW_DURCHLAUF_ANZAHL)
    {
        erw_ablehnen(lauf, routine, -1, -1, "Es sind zu viele Blöcke");
        return -1;
    }
    return spf_ir_block_hinzufügen(lauf->schöpfer->pspeicher, r, bis_text("durchlauf"))->id;
}

static int64_t
erw_neuer_blockparameter(SSS_lauf_t* lauf, int64_t routine, int64_t block, uint32_t typ)
{
    if (erw_ändern(lauf, routine) == NULL)
    {
        return -1;
    }
    SPF_ir_block_t* b = erw_ir_block(lauf, routine, block);
    if (b == NULL || block == 0)
    {
        erw_ablehnen(lauf, routine, block, -1, b == NULL ? "Den Block gibt es nicht" : "Der Einstieg kann keine Parameter haben");
        return -1;
    }
    int64_t wert = erw_neuer_wert(lauf, routine, typ);
    if (wert >= 0)
    {
        bis_sf_hinzufügen(lauf->schöpfer->pspeicher, &b->parameter, (g32)wert);
    }
    return wert;
}

static int64_t
erw_teile_block(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index)
{
    if (erw_ändern(lauf, routine) == NULL)
    {
        return -1;
    }
    const SPF_ir_anweisung_t* erster = erw_ir_anweisung(lauf, routine, block, index);
    if (erster == NULL)
    {
        erw_ablehnen(lauf, routine, block, index, "Den Befehl gibt es nicht");
        return -1;
    }
    SPF_ir_ort_t ort = erster->ort;
    int64_t neu = erw_neuer_block(lauf, routine);
    if (neu < 0)
    {
        return -1;
    }
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    SPF_ir_block_t* alt = erw_ir_block(lauf, routine, block);
    SPF_ir_block_t* ziel = erw_ir_block(lauf, routine, neu);
    for (n64 i = (n64)index; i < bis_sf_anzahl(&alt->anweisungen); ++i)
    {
        bis_sf_hinzufügen(sp, &ziel->anweisungen, bis_sf_wert(&alt->anweisungen, i));
    }
    while (bis_sf_anzahl(&alt->anweisungen) > (n64)index)
    {
        bis_sf_entfernen_ende(&alt->anweisungen);
    }
    SPF_ir_anweisung_t sprung = {
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = (g32)neu,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .ort = ort,
    };
    bis_sf_hinzufügen(sp, &alt->anweisungen, sprung);
    return neu;
}

static w32
erw_nummer_passt(int64_t nummer)
{
    return nummer >= -1 && nummer < ERW_DURCHLAUF_ANZAHL;
}

// `alt` ist der Befehl, dessen Platz er einnimmt, oder NULL. Der Text sagt, was nicht geht, NULL: alles gut
static const char*
erw_befehl_innen(SSS_lauf_t* lauf, SPF_ir_routine_t* r, const SSS_befehl_t* b, const int64_t* werte,
    const SPF_ir_anweisung_t* alt, SPF_ir_anweisung_t* erg)
{
    if (b == NULL)
    {
        return "Der Befehl fehlt";
    }
    SPF_ir_op_e op = erw_ir_befehl_innen(b->art);
    w32 verzweigt = op == SPF_IR_OP_VERZWEIGUNG;
    w32 gleich = alt != NULL && alt->op == op;
    if (op == SPF_IR_OP_UNGÜLTIG || (op == SPF_IR_OP_WERKBANK && !gleich))
    {
        return "Diese Art von Befehl gibt es nicht";
    }
    SPF_ir_typ_e typ = SPF_IR_TYP_EINHEIT;
    SPF_ir_typ_e quelltyp = SPF_IR_TYP_EINHEIT;
    if (!erw_ir_typ_innen(b->typ, &typ) ||
        (op == SPF_IR_OP_WANDELN && (b->zahl < 0 || b->zahl > UINT32_MAX || !erw_ir_typ_innen((uint32_t)b->zahl, &quelltyp))))
    {
        return "Diesen Typ gibt es nicht";
    }
    if (!erw_nummer_passt(b->ziel) || !erw_nummer_passt(b->links) || !erw_nummer_passt(b->rechts) ||
        !erw_nummer_passt(b->dann_block) || !erw_nummer_passt(b->sonst_block) || !erw_nummer_passt(b->panik_routine))
    {
        return "Eine Nummer im Befehl gibt es nicht";
    }
    n64 bisher = bis_sf_anzahl(&r->aufruf_argumente);
    if (b->argumente < 0 || b->sonst_argumente < 0 || b->argumente > UINT16_MAX || b->sonst_argumente > UINT16_MAX ||
        (!verzweigt && b->sonst_argumente > 0) || bisher >= ERW_DURCHLAUF_ANZAHL)
    {
        return "So viele Argumente kann er nicht haben";
    }
    g32 anzahl = (g32)(b->argumente + b->sonst_argumente);
    w32 behalten = werte == NULL && alt != NULL && alt->arg_anzahl == b->argumente &&
        (alt->op == SPF_IR_OP_VERZWEIGUNG ? alt->sonst_arg_anzahl : 0) == b->sonst_argumente;
    if (werte == NULL && anzahl > 0 && !behalten)
    {
        return "Er nennt Argumente, aber keine Werte dafür";
    }
    for (g32 k = 0; k < anzahl && !behalten; ++k)
    {
        if (werte[k] < 0 || werte[k] >= r->nächste_wert_id)
        {
            return "Ein Argument ist ein Wert, den es nicht gibt";
        }
    }
    *erg = (SPF_ir_anweisung_t){
        .op = op,
        .typ = typ,
        .ziel = (g32)b->ziel,
        .op1 = (g32)b->links,
        .op2 = (g32)b->rechts,
        .breite_ergebnisse = gleich ? alt->breite_ergebnisse : 0,
        .ganz_wert = op == SPF_IR_OP_WANDELN ? (g64)quelltyp
            : op == SPF_IR_OP_KONST_GANZ ? spf_ir_ganz_kürzen(b->zahl, typ) : b->zahl,
        .ganz_hoch = b->hoch,
        .dezimal_wert = b->dezimal,
        .block_dann = (g32)b->dann_block,
        .block_sonst = (g32)b->sonst_block,
        .arg_start = behalten ? alt->arg_start : (g32)bisher,
        .arg_anzahl = (g32)b->argumente,
        .sonst_arg_start = behalten ? alt->sonst_arg_start : (g32)(bisher + (n64)b->argumente),
        .sonst_arg_anzahl = (g32)b->sonst_argumente,
        .standard_wirt = gleich && alt->ganz_wert == b->zahl && alt->standard_wirt,
        .panik_routine = (g32)b->panik_routine + 1,
        .rufstelle = alt != NULL ? alt->rufstelle : 0,
        .ort = alt != NULL ? alt->ort : r->ort,
    };
    for (g32 k = 0; k < anzahl && !behalten; ++k)
    {
        bis_sf_hinzufügen(lauf->schöpfer->pspeicher, &r->aufruf_argumente, (g32)werte[k]);
    }
    return NULL;
}

static uint32_t
erw_füge_befehl_ein(
    SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, const SSS_befehl_t* befehl, const int64_t* werte)
{
    SPF_ir_routine_t* r = erw_ändern(lauf, routine);
    if (r == NULL)
    {
        return 0;
    }
    SPF_ir_block_t* b = erw_ir_block(lauf, routine, block);
    if (b == NULL || index < 0 || (n64)index > bis_sf_anzahl(&b->anweisungen))
    {
        erw_ablehnen(lauf, routine, block, index, "Die Stelle gibt es nicht");
        return 0;
    }
    SPF_ir_anweisung_t neu;
    const char* grund = erw_befehl_innen(lauf, r, befehl, werte, NULL, &neu);
    if (grund != NULL)
    {
        erw_ablehnen(lauf, routine, block, index, grund);
        return 0;
    }
    n64 anzahl = bis_sf_anzahl(&b->anweisungen);
    if (anzahl > 0)
    {
        neu.ort = bis_sf_element(&b->anweisungen, (n64)index < anzahl ? (n64)index : anzahl - 1)->ort;
    }
    bis_sf_hinzufügen(lauf->schöpfer->pspeicher, &b->anweisungen, neu);
    for (n64 i = anzahl; i > (n64)index; --i)
    {
        *bis_sf_element(&b->anweisungen, i) = *bis_sf_element(&b->anweisungen, i - 1);
    }
    *bis_sf_element(&b->anweisungen, (n64)index) = neu;
    return 1;
}

static uint32_t
erw_ersetze_befehl(
    SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index, const SSS_befehl_t* befehl, const int64_t* werte)
{
    SPF_ir_routine_t* r = erw_ändern(lauf, routine);
    if (r == NULL)
    {
        return 0;
    }
    SPF_ir_anweisung_t* alt = erw_ir_anweisung(lauf, routine, block, index);
    SPF_ir_anweisung_t neu;
    const char* grund = alt == NULL ? "Den Befehl gibt es nicht" : erw_befehl_innen(lauf, r, befehl, werte, alt, &neu);
    if (grund != NULL)
    {
        erw_ablehnen(lauf, routine, block, index, grund);
        return 0;
    }
    *alt = neu;
    return 1;
}

static uint32_t
erw_entferne_befehl(SSS_lauf_t* lauf, int64_t routine, int64_t block, int64_t index)
{
    if (erw_ändern(lauf, routine) == NULL)
    {
        return 0;
    }
    if (erw_ir_anweisung(lauf, routine, block, index) == NULL)
    {
        erw_ablehnen(lauf, routine, block, index, "Den Befehl gibt es nicht");
        return 0;
    }
    SPF_ir_block_t* b = erw_ir_block(lauf, routine, block);
    for (n64 i = (n64)index; i + 1 < bis_sf_anzahl(&b->anweisungen); ++i)
    {
        *bis_sf_element(&b->anweisungen, i) = *bis_sf_element(&b->anweisungen, i + 1);
    }
    bis_sf_entfernen_ende(&b->anweisungen);
    return 1;
}

static int64_t
erw_ersetze_wert(SSS_lauf_t* lauf, int64_t routine, int64_t alt, int64_t neu)
{
    SPF_ir_routine_t* r = erw_ändern(lauf, routine);
    if (r == NULL)
    {
        return -1;
    }
    if (alt < 0 || neu < 0 || alt >= r->nächste_wert_id || neu >= r->nächste_wert_id)
    {
        erw_ablehnen(lauf, routine, -1, -1, "Den Wert gibt es nicht");
        return -1;
    }
    int64_t anzahl = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke) && alt != neu; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 i = 0; i < bis_sf_anzahl(&b->anweisungen); ++i)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
            if (a->ziel == neu)
            {
                continue;
            }
            if (a->op1 == alt)
            {
                a->op1 = (g32)neu;
                anzahl += 1;
            }
            if (a->op2 == alt)
            {
                a->op2 = (g32)neu;
                anzahl += 1;
            }
            g32 sonst = a->op == SPF_IR_OP_VERZWEIGUNG ? a->sonst_arg_anzahl : 0;
            for (g32 k = 0; k < a->arg_anzahl + sonst; ++k)
            {
                g32 stelle = k < a->arg_anzahl ? a->arg_start + k : a->sonst_arg_start + k - a->arg_anzahl;
                if (bis_sf_wert(&r->aufruf_argumente, stelle) == alt)
                {
                    bis_sf_wert(&r->aufruf_argumente, stelle) = (g32)neu;
                    anzahl += 1;
                }
            }
        }
    }
    return anzahl;
}

static int64_t
erw_neuer_text(SSS_lauf_t* lauf, SSS_text_t text)
{
    if (lauf->phase != ERW_PHASE_DURCHLAUF || text.größe < 0 || text.größe > INT32_MAX || (text.daten == NULL && text.größe > 0))
    {
        erw_ablehnen(lauf, -1, -1, -1, "Der Text hat keine gültige Länge");
        return -1;
    }
    return spf_ir_text_internieren(lauf->schöpfer->pspeicher, lauf->bau->modul,
        (BIS_text_t){ .daten = (char*)text.daten, .größe = text.größe, .länge = text.größe });
}

static int64_t
erw_neues_global(SSS_lauf_t* lauf, SSS_text_t name, int64_t bytes, int64_t ausrichtung)
{
    BIS_text_t eingabe = erw_eingabe(name);
    if (lauf->phase != ERW_PHASE_DURCHLAUF || eingabe.größe <= 0 || eingabe.größe > 200 || bytes <= 0 || bytes > INT32_MAX ||
        ausrichtung < 1 || ausrichtung > 16 || (ausrichtung & (ausrichtung - 1)) != 0)
    {
        erw_ablehnen(lauf, -1, -1, -1, "Ein Global braucht einen Namen bis 200 Bytes, eine Größe und eine Ausrichtung von 1 bis 16");
        return -1;
    }
    // Der Schrägstrich hält es von den Namen aus dem Quelltext getrennt
    SPF_ir_modul_t* m = lauf->bau->modul;
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    BIS_text_t voll = spf_diagnostik_formatieren(
        sp, "%s/%.*s", lauf->erweiterung->name.daten, (int)eingabe.größe, eingabe.daten);
    SPF_ir_global_t* g = spf_ir_global_suchen(m, voll);
    if (g == NULL)
    {
        g = spf_ir_global_hinzufügen(sp, m, voll, SPF_IR_TYP_ZEIGER, bytes, ausrichtung);
    }
    else if (g->byte_größe != bytes || g->ausrichtung != ausrichtung)
    {
        erw_ablehnen(lauf, -1, -1, -1, "Das Global gibt es schon in anderer Größe");
        return -1;
    }
    return g->id;
}

// --- Ausführen -----------------------------------------------------------------------------------

SPF_erweiterung_t*
spf_erweiterung_durchlauf_laden(SPF_schöpfer_t* schöpfer, BIS_text_t name, BIS_text_t* meldung)
{
    BIS_speicher_t* sp = schöpfer->pspeicher;
    SPF_erweiterungen_t* e = schöpfer->erweiterungen;
    name = erw_text_kopieren(sp, name.daten, name.größe);
    if (!erw_name_erlaubt(name))
    {
        *meldung = spf_diagnostik_formatieren(sp, "Unbekannter Durchlauf '%s': Eine Erweiterung heißt nur nach Buchstaben, "
            "Ziffern, '_' und '-'.", name.daten);
        return NULL;
    }
    if (e == NULL || e->abgeschaltet)
    {
        *meldung = spf_diagnostik_formatieren(
            sp, "Den Durchlauf »%s« gibt es nicht, denn Erweiterungen sind abgeschaltet.", name.daten);
        return NULL;
    }
    bis_bs_sperre_sperren(&e->sperre);
    SPF_erweiterung_t* erg = erw_bereitstellen(e, sp, name, meldung);
    bis_bs_sperre_entsperren(&e->sperre);
    if (erg != NULL && erg->durchlauf == 0)
    {
        *meldung = spf_diagnostik_formatieren(sp, "Die Erweiterung »%s« ist kein Durchlauf.", name.daten);
        return NULL;
    }
    return erg;
}

// Ein Aufruf über einen Wert merkt sich, welche seiner Ergebnisse Bündel zu 32 Byte sind; davon weiß die Schnittstelle
// nichts. Gebraucht wird es nur, wo ein solches Ergebnis ankommt
static void
erw_breite_ergebnisse(SPF_ir_routine_t* r)
{
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke) && r->hatte_breite_werte; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        SPF_ir_anweisung_t* ruf = NULL;
        for (n64 i = 0; i < bis_sf_anzahl(&b->anweisungen); ++i)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
            ruf = a->op == SPF_IR_OP_AUFRUF_INDIREKT ? a : a->op == SPF_IR_OP_AUFRUF ? NULL : ruf;
            w32 kommt_an = a->op == SPF_IR_OP_ERGEBNIS || (a == ruf && a->ziel >= 0);
            if (ruf != NULL && kommt_an && spf_ir_typ_ist_breites_bündel(a->typ))
            {
                ruf->breite_ergebnisse |= 1U << (a == ruf ? 0 : a->ganz_wert);
            }
        }
    }
}

static w32
erw_durchlauf_prüfen(SSS_lauf_t* lauf)
{
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    SPF_ir_modul_t* modul = lauf->bau->modul;
    SPF_ir_mangel_t mangel = {0};
    BIS_text_t text;
    if (spf_ir_streng_prüfen(modul, &mangel))
    {
        for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
        {
            SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, i);
            erw_breite_ergebnisse(r);
            spf_ir_cfg_neu_aufbauen(sp, r);
        }
        // Was nur der gewöhnliche Prüfer merkt, soll trotzdem die Erweiterung nennen
        SPF_diagnostik_t* diag = spf_diagnostik(sp);
        if (spf_ir_modul_prüfen(sp, modul, diag))
        {
            spf_opt_variablen_abgleichen(sp, modul);
            return true;
        }
        const SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, 0);
        text = spf_diagnostik_formatieren(sp, "Nach dem Durchlauf »%s« ist die IR ungültig: %s.",
            lauf->erweiterung->name.daten, m->fehler->text.daten);
    }
    else
    {
        const SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, mangel.routine);
        const SPF_ir_anweisung_t* a = erw_ir_anweisung(lauf, mangel.routine, mangel.block, mangel.index);
        BIS_text_t name = erw_routine_kurz(r);
        BIS_text_t ort = a != NULL
            ? spf_diagnostik_formatieren(sp, ", Block %lld, Befehl %lld (%s)", (long long)mangel.block,
                  (long long)mangel.index, spf_ir_op_name(a->op))
            : mangel.block >= 0 ? spf_diagnostik_formatieren(sp, ", Block %lld", (long long)mangel.block) : bis_text("");
        text = spf_diagnostik_formatieren(sp, "Nach dem Durchlauf »%s« ist die IR ungültig: »%.*s«%s %s.",
            lauf->erweiterung->name.daten, (int)name.größe, name.daten, ort.daten, mangel.was);
    }
    spf_diagnostik_melden_fehler(sp, lauf->diagnostik,
        erw_befehl_spanne(lauf, mangel.routine, mangel.block, mangel.index),
        spf_fehler(sp, text, SPF_FEHLER_KENNUNG_ERWEITERUNG));
    return false;
}

w32
spf_erweiterung_durchlaufen(
    SPF_schöpfer_t* schöpfer, SPF_erweiterung_t* erweiterung, const SPF_backend_auftrag_t* auftrag, n32 zeitpunkt)
{
    if ((erweiterung->durchlauf & 1U << zeitpunkt) == 0)
    {
        return true;
    }
    SPF_ir_modul_t* modul = auftrag->modul;
    w32 messen = spf_schöpfer_hat_empfänger(schöpfer);
    SPF_ereignis_t ereignis = {
        .art = SPF_EREIGNIS_ART_DURCHLAUF,
        .quelle = bis_text(""),
        .routine = { .name = bis_text(""), .pass = erweiterung->name },
    };
    for (n64 i = 0; messen && i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        ereignis.routine.befehle_vorher += spf_ir_routine_befehle(bis_sf_element(&modul->routinen, i));
    }
    n64 anfang = messen ? spf_schöpfer_zeit_ns(schöpfer) : 0;

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    ERW_bau_t bau = { .auftrag = auftrag, .modul = modul };
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_DURCHLAUF,
        .speicher = &speicher,
        .schöpfer = schöpfer,
        .erweiterung = erweiterung,
        .diagnostik = auftrag->diagnostik,
        .bau = &bau,
    };
    erw_betreten(schöpfer->erweiterungen);
    erweiterung->Durchlaufen(&erw_ersteller, &lauf, zeitpunkt);
    erw_verlassen(schöpfer->erweiterungen);
    w32 gut = !spf_diagnostik_hat_fehler(*auftrag->diagnostik) && (!bau.geändert || erw_durchlauf_prüfen(&lauf));
    bis_speicher_arena_zerstören(&speicher);

    if (messen && gut)
    {
        ereignis.routine.dauer_ns = spf_schöpfer_zeit_ns(schöpfer) - anfang;
        for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
        {
            ereignis.routine.befehle += spf_ir_routine_befehle(bis_sf_element(&modul->routinen, i));
        }
        spf_schöpfer_ereignis_melden(schöpfer, &ereignis);
    }
    return gut;
}
