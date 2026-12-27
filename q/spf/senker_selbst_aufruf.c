// Routinen über ihre Metadaten rufen (k/introspection.md 13): eingebunden von spf/senker_selbst.c.
//
// Ruft das Programm `Selbst/Rufe` oder `Selbst/AlsRoutine`, nennt die Tabelle jeder Routine deren Adresse und eine
// Schale. Die Schale gibt es je Signatur einmal: `(adresse | N64; ergebnisse, argumente | [*]Beliebig)`. Sie lädt die
// Argumente, ruft die Adresse und legt die Ergebnisse ab. Die Typen hat `Rufe` schon verglichen.
//
// Ohne einen solchen Ruf bleiben beide Felder null, und keine Routine kommt nur wegen `Info` ins Programm.

static w32
senker_selbst_ist_aufruf(BIS_text_t name)
{
    return bis_text_ist_gleich(name, bis_text("Rufe")) || bis_text_ist_gleich(name, bis_text("KannRufen")) ||
        bis_text_ist_gleich(name, bis_text("AufrufstelleVon"));
}

// `datei` ist mitgeliefert, `name` einer der drei von oben
static void
senker_selbst_aufruf_merken(
    SPF_senker_t* s, BIS_text_t name, BIS_text_t datei, g32 routine_id, const SEM_datentyp_t* r_dt)
{
    BIS_text_t ende = bis_text("selbst.sss");
    if (datei.größe < ende.größe ||
        memcmp(datei.daten + datei.größe - ende.größe, ende.daten, (size_t)ende.größe) != 0)
    {
        return;
    }
    if (bis_text_ist_gleich(name, bis_text("Rufe")))
    {
        s->selbst_rufe = routine_id + 1;
        // (symbol; ergebnisse | []Beliebig; argumente | ..Beliebig)
        s->selbst_beliebig = (*(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, 1))->feld.basis;
    }
    else if (bis_text_ist_gleich(name, bis_text("KannRufen")))
    {
        s->selbst_kann_rufen = routine_id + 1;
    }
    else
    {
        s->selbst_aufrufstelle = routine_id + 1;
    }
}

// Ruft jemand außerhalb von std/selbst über Metadaten? `AlsRoutine` ist generisch, seine Ausprägungen gibt es nur,
// wenn das Programm sie braucht; sie zählen über `AufrufstelleVon`.
static w32
senker_selbst_wird_gerufen(SPF_senker_t* s)
{
    if (s->selbst_aufrufstelle == 0 || bis_sf_anzahl(&s->selbst) == 0)
    {
        return false;
    }
    // Eine Tabelle aus diesem Stück füllt kein späteres mehr, und das kann rufen: `s |= Selbst/Info(F)`, dann `Rufe(s; …)`
    if (senker_wächst(s) && !s->nur_anfangswerte)
    {
        return true;
    }
    for (n64 ri = 0; ri < bis_sf_anzahl(&s->modul->routinen); ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, ri);
        if (r->id + 1 == s->selbst_rufe || r->id + 1 == s->selbst_kann_rufen)
        {
            continue;
        }
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if ((a->op == SPF_IR_OP_AUFRUF || a->op == SPF_IR_OP_ROUTINE_ADRESSE) && a->ganz_wert >= 0 &&
                    (a->ganz_wert + 1 == s->selbst_rufe || a->ganz_wert + 1 == s->selbst_kann_rufen ||
                     a->ganz_wert + 1 == s->selbst_aufrufstelle))
                {
                    return true;
                }
            }
        }
    }
    return false;
}

static g32
senker_selbst_parameter(SPF_senker_t* s, SPF_ir_routine_t* r, g32 nr, const char* name, SPF_ir_typ_e typ)
{
    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, typ);
    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, bis_text((char*)name));
    bis_sf_hinzufügen(s->speicher, &r->parameter_nische, (w32)false);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_PARAMETER,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = nr,
    };
    return senker_emit(s, a, true);
}

// Worauf das `nr`-te `Beliebig` der Liste zeigt
static g32
senker_selbst_beliebig_daten(SPF_senker_t* s, g32 liste, SEM_datentyp_t* beliebig, g32 nr)
{
    g32 adr = senker_adresse_versetzen(s, liste, nr * senker_datentyp_größe(beliebig));
    return senker_emit_laden(s, senker_selbst_feld(s, adr, beliebig, "daten", NULL), SPF_IR_TYP_ZEIGER);
}

static void
senker_selbst_schale_senken(SPF_senker_t* s, SPF_ir_routine_t* r, SEM_datentyp_t* r_dt)
{
    SEM_datentyp_t* beliebig = senker_selbst_voll(s->selbst_beliebig);
    g32 adresse = senker_selbst_parameter(s, r, 0, "adresse", SPF_IR_TYP_N64);
    g32 ergebnisse = senker_selbst_parameter(s, r, 1, "ergebnisse", SPF_IR_TYP_ZEIGER);
    g32 argumente = senker_selbst_parameter(s, r, 2, "argumente", SPF_IR_TYP_ZEIGER);

    g32 p_anz = bis_feld_anzahl(r_dt->routine.parameter);
    g32* werte = s->speicher->Anfordern(s->speicher, (g64)(p_anz > 0 ? p_anz : 1) * (g64)sizeof(g32));
    for (g32 i = 0; i < p_anz; ++i)
    {
        SEM_datentyp_t* dt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i);
        // Ein Parameter ohne Größe steht in der IR als G32
        werte[i] = spf_ir_typ_von_datentyp(dt) == SPF_IR_TYP_EINHEIT
            ? senker_konst_ganz(s, SPF_IR_TYP_G32, 0)
            : senker_wert_laden(s, senker_selbst_beliebig_daten(s, argumente, beliebig, i), dt);
    }

    g32 mehrere = bis_feld_anzahl(r_dt->routine.rückgaben);
    SEM_datentyp_t* einzige = r_dt->routine.rückgabe;
    g32 e_anz = mehrere > 0 ? mehrere : einzige != NULL && einzige->art != SPF_DATENTYP_ART_EINHEIT ? 1 : 0;
    g32* ziele = s->speicher->Anfordern(s->speicher, (g64)(e_anz > 0 ? e_anz : 1) * (g64)sizeof(g32));
    g32* erg = s->speicher->Anfordern(s->speicher, (g64)(e_anz > 0 ? e_anz : 1) * (g64)sizeof(g32));
    g32* kopien = s->speicher->Anfordern(s->speicher, (g64)(e_anz > 0 ? e_anz : 1) * (g64)sizeof(g32));
    for (g32 k = 0; k < e_anz; ++k)
    {
        SEM_datentyp_t* dt = mehrere > 0 ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, k) : einzige;
        ziele[k] = senker_selbst_beliebig_daten(s, ergebnisse, beliebig, k);
        kopien[k] = e_anz > 1 && senker_ist_aggregat(dt)
            ? senker_emit_alloka(s, senker_datentyp_größe(dt)) : SPF_IR_WERT_UNGÜLTIG;
    }

    SPF_ir_typ_e typ = einzige != NULL ? spf_ir_typ_von_datentyp(einzige) : SPF_IR_TYP_EINHEIT;
    SPF_ir_anweisung_t aufruf = {
        .op = SPF_IR_OP_AUFRUF_INDIREKT,
        .typ = typ,
        .op1 = adresse,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 1, // über einen Routinenwert
        .ganz_hoch = senker_rückgabe_bytes(r_dt, einzige),
        .breite_ergebnisse = senker_breite_ergebnisse(r_dt),
        .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
        .arg_anzahl = p_anz,
    };
    for (g32 i = 0; i < p_anz; ++i)
    {
        bis_sf_hinzufügen(s->speicher, &r->aufruf_argumente, werte[i]);
    }
    erg[0] = senker_emit(s, aufruf, typ != SPF_IR_TYP_EINHEIT);

    // Erst alle Ergebnisse auslesen, dann Verbunde sichern (ihre Adresse kann auf ein Ziel zeigen), dann schreiben
    for (g32 k = 0; k < mehrere; ++k)
    {
        erg[k] = senker_emit_ergebnis(
            s, k, spf_ir_typ_von_datentyp(*(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, k)));
    }
    for (g32 durchgang = 0; durchgang < 2; ++durchgang)
    {
        for (g32 k = 0; k < e_anz; ++k)
        {
            SEM_datentyp_t* dt = mehrere > 0
                ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, k) : einzige;
            if (durchgang == 1)
            {
                senker_wert_in_slot_schreiben(s, ziele[k], erg[k], dt);
            }
            else if (kopien[k] != SPF_IR_WERT_UNGÜLTIG)
            {
                senker_wert_in_slot_schreiben(s, kopien[k], erg[k], dt);
                erg[k] = kopien[k];
            }
        }
    }
    senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
}

static g32
senker_selbst_schale(SPF_senker_t* s, SEM_datentyp_t* r_dt)
{
    BIS_text_t schlüssel = senker_typ_name(s, "__selbst_schale::", r_dt);
    for (n64 i = 0; i < bis_sf_anzahl(&s->selbst_schalen); ++i)
    {
        const SPF_senker_selbst_schale_t* e = bis_sf_element(&s->selbst_schalen, i);
        if (bis_text_ist_gleich(e->schlüssel, schlüssel))
        {
            return e->routine_id;
        }
    }

    SPF_ir_routine_t* außen = s->aktuelle_routine;
    g32 außen_block = s->aktueller_block;
    SPF_ir_routine_t* r = senker_selbst_routine(s, schlüssel.daten);
    SPF_senker_selbst_schale_t neu = { .schlüssel = schlüssel, .routine_id = r->id };
    bis_sf_hinzufügen(s->speicher, &s->selbst_schalen, neu);
    senker_selbst_schale_senken(s, r, r_dt);
    s->aktuelle_routine = außen;
    s->aktueller_block = außen_block;
    return neu.routine_id;
}

static void
senker_selbst_adresse_ablegen(SPF_senker_t* s, g32 adr, SEM_datentyp_t* stelle, const char* feld, g32 routine_id)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ROUTINE_ADRESSE,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = routine_id,
    };
    senker_emit_speichern(s, senker_selbst_feld(s, adr, stelle, feld, NULL), senker_emit(s, a, true), SPF_IR_TYP_ZEIGER);
}

// `aufruf` in der `Signatur` an `adr` füllen; ohne Rumpf (Vertragsmethode) oder feste Signatur bleibt das Feld null
static void
senker_selbst_aufrufstelle(SPF_senker_t* s, g32 adr, SEM_datentyp_t* signatur, const SPF_senker_selbst_t* eintrag)
{
    if (!s->selbst_aufrufbar || s->selbst_beliebig == NULL || eintrag->routine == NULL || sem_routine_kein_wert_grund(eintrag->dekl) != NULL)
    {
        return;
    }
    const SPF_senker_symbol_eintrag_t* ziel = senker_modul_symbol_suchen(s, eintrag->routine, bis_text(""));
    if (ziel == NULL || ziel->routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return;
    }
    SEM_datentyp_t* stelle = NULL;
    g32 stelle_adr = senker_selbst_feld(s, adr, signatur, "aufruf", &stelle);
    stelle = senker_selbst_voll(stelle);
    senker_selbst_adresse_ablegen(s, stelle_adr, stelle, "adresse", ziel->routine_id);
    senker_selbst_adresse_ablegen(s, stelle_adr, stelle, "schale", senker_selbst_schale(s, eintrag->signatur));
}
