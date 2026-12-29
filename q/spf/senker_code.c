// Werte vom Typ `Code` (k/code-generation.md, Abschnitt 3). Wird von senker.c eingebunden.

static g32 senker_werkbank_ruf(SPF_senker_t* s, g32 ruf, const g32* werte, g32 anzahl, SPF_ir_typ_e typ);

// `#code { … }`: ohne Lücken ein fester Text, sonst setzt ihn die VM zusammen (spf/vm_code.c)
static g32
senker_code_senken(SPF_senker_t* s, const SYN_code_t* code)
{
    g32 lücken = bis_feld_anzahl(code->lücken);
    if (lücken == 0)
    {
        return senker_konst_text(s, code->ende);
    }
    char* schema = s->speicher->Anfordern(s->speicher, lücken + 1);
    g32* werte = s->speicher->Anfordern(s->speicher, (3 * lücken + 2) * (g64)sizeof(g32));
    for (g32 i = 0; i < lücken; ++i)
    {
        const SYN_code_lücke_t* l = bis_feld_zgr_element(code->lücken, i);
        w32 ist_code = l->ausdruck->datentyp != NULL && l->ausdruck->datentyp->art == SPF_DATENTYP_ART_CODE;
        w32 ist_alles = ist_code && code->ist_ausdruck && lücken == 1 && l->davor.größe == 0 && code->ende.größe == 0;
        schema[i] = ist_alles ? 'G' : (ist_code ? "NATLP" : "natlp")[l->art];
        werte[2 + 3 * i] = senker_ausdruck_senken(s, l->ausdruck);
        if (werte[2 + 3 * i] == SPF_IR_WERT_UNGÜLTIG)
        {
            return SPF_IR_WERT_UNGÜLTIG;
        }
    }
    schema[lücken] = '\0';
    werte[0] = senker_konst_text(s, bis_text(schema));
    for (g32 i = 0; i < lücken; ++i)
    {
        const SYN_code_lücke_t* l = bis_feld_zgr_element(code->lücken, i);
        werte[1 + 3 * i] = senker_konst_text(s, l->davor);
        werte[3 + 3 * i] = senker_konst_text(s, l->quelltext);
    }
    werte[3 * lücken + 1] = senker_konst_text(s, code->ende);
    return senker_werkbank_ruf(s, SPF_WERKBANK_CODE_BAUEN, werte, 3 * lücken + 2, SPF_IR_TYP_ZEIGER);
}

// Liegt in einem Wert dieses Typs `Code`? Hinter Zeigern und Sichten sucht das nicht: Ihr Ziel fällt dort auf, wo es
// entsteht
static w32
senker_enthält_code(SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt))
    {
        return false;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_CODE: return true;
        case SPF_DATENTYP_ART_FELD: return dt->feld.anzahl >= 0 && senker_enthält_code(dt->feld.basis);
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        case SPF_DATENTYP_ART_VARIANTE: break;
        default: return false;
    }
    if (dt->enthält_code == SEM_CODE_UNBEKANNT)
    {
        w32 erg = false;
        w32 ist_variante = dt->art == SPF_DATENTYP_ART_VARIANTE;
        g32 anzahl = bis_feld_anzahl(ist_variante ? dt->variante.einträge : dt->schablone.eigenschaften);
        for (g32 i = 0; i < anzahl && !erg; ++i)
        {
            if (ist_variante)
            {
                const SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
                erg = senker_enthält_code(e->einzel_typ) || senker_enthält_code(e->felder_schablone);
            }
            else
            {
                const SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                erg = senker_enthält_code(e->datentyp);
            }
        }
        dt->enthält_code = erg ? SEM_CODE_JA : SEM_CODE_NEIN;
    }
    return dt->enthält_code == SEM_CODE_JA;
}

// Merkt sich, dass die aktuelle Routine an `spanne` einen Wert mit `Code` hat; je Routine genügt die erste Stelle
static void
senker_code_vermerken(SPF_senker_t* s, SEM_datentyp_t* dt, SPF_spanne_t spanne)
{
    if (s->aktuelle_routine == NULL || !senker_enthält_code(dt))
    {
        return;
    }
    n64 anzahl = bis_sf_anzahl(&s->code_verwendungen);
    if (anzahl > 0 && bis_sf_element(&s->code_verwendungen, anzahl - 1)->routine_id == s->aktuelle_routine->id)
    {
        return;
    }
    SPF_senker_code_verwendung_t v = { .routine_id = s->aktuelle_routine->id, .spanne = spanne };
    bis_sf_hinzufügen(s->speicher, &s->code_verwendungen, v);
}

w32
spf_senker_code_prüfen(SPF_senker_t* s, g32 start_id)
{
    if (s->modul == NULL || bis_sf_anzahl(&s->code_verwendungen) == 0)
    {
        return true;
    }
    const n8* erreicht = spf_ir_laufzeit_routinen(s->speicher, s->modul, start_id);
    w32 ok = true;
    for (n64 i = 0; erreicht != NULL && i < bis_sf_anzahl(&s->code_verwendungen); ++i)
    {
        const SPF_senker_code_verwendung_t* v = bis_sf_element(&s->code_verwendungen, i);
        if (erreicht[v->routine_id])
        {
            spf_diagnostik_melden_fehler(s->speicher, s->diagnostik, v->spanne,
                spf_fehler(s->speicher,
                    bis_text("Code gibt es nur beim Erstellen, hier käme er ins fertige Programm. '#einfügen' setzt ihn ein."),
                    SPF_FEHLER_KENNUNG_BEDINGT_FEHLER));
            ok = false;
        }
    }
    return ok;
}
