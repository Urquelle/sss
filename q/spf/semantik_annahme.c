// Warnung bei Aufrufen mit Wirkung in `annahme(…)`: In »schnell« und »klein« entfällt der ganze
// Ausdruck. Maßstab ist die Signatur: wer einen Zeiger oder eine Sicht bekommt, kann
// schreiben. Wirkungen ohne solchen Parameter (z. B. eine globale Variable) werden nicht erkannt.
// Wird von semantik.c eingebunden.

static w32
sem_typ_erlaubt_schreiben(SEM_datentyp_t* typ, g32 tiefe)
{
    if (typ == NULL || tiefe > 2)
    {
        return false;
    }
    switch (typ->art)
    {
        case SPF_DATENTYP_ART_ZEIGER:
            return true;
        case SPF_DATENTYP_ART_FELD:
            // nur Sichten `[]T`; ein Feld fester Größe wird als Kopie übergeben
            return typ->feld.anzahl < 0;
        case SPF_DATENTYP_ART_VARIANTE:
        {
            // `Option[*T]` und ähnliche
            g32 anzahl = bis_feld_anzahl(typ->generik_typ_args);
            for (g32 i = 0; i < anzahl; ++i)
            {
                SEM_datentyp_t* argument = *(SEM_datentyp_t**)bis_feld_zgr_element(typ->generik_typ_args, i);
                if (sem_typ_erlaubt_schreiben(argument, tiefe + 1))
                {
                    return true;
                }
            }
            return false;
        }
        default:
            return false;
    }
}

static void
sem_annahme_aufruf_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
    SEM_datentyp_t* typ = basis != NULL ? basis->datentyp : NULL;
    if (typ == NULL || typ->art != SPF_DATENTYP_ART_ROUTINE)
    {
        SEM_symbol_t* routine = knoten->ausdruck->aufruf.aufgelöste_routine;
        typ = routine != NULL ? routine->datentyp : NULL;
    }
    if (typ == NULL || typ->art != SPF_DATENTYP_ART_ROUTINE)
    {
        return; // z. B. eine Umwandlung wie N64(x)
    }

    w32 schreibt = false;
    g32 anzahl = bis_feld_anzahl(typ->routine.parameter);
    for (g32 i = 0; i < anzahl && !schreibt; ++i)
    {
        schreibt = sem_typ_erlaubt_schreiben(*(SEM_datentyp_t**)bis_feld_zgr_element(typ->routine.parameter, i), 0);
    }
    if (!schreibt)
    {
        return;
    }

    // Definitionsprüfung und Ausprägungen sehen dieselbe Stelle mehrfach
    g32 meldungen = bis_feld_anzahl(semantik->diagnostik->meldungen);
    for (g32 i = 0; i < meldungen; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        if (m != NULL && m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_ANNAHME_WIRKUNG &&
            m->spanne.von.versatz == knoten->spanne.von.versatz &&
            bis_text_ist_gleich(m->spanne.von.quelldatei, knoten->spanne.von.quelldatei))
        {
            return;
        }
    }

    BIS_text_t name = bis_text("diese Routine");
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        name = basis->ausdruck->bezeichner.wert;
    }
    else if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        SYN_knoten_t* eigenschaft = basis->ausdruck->eigenschaft.eigenschaft;
        if (eigenschaft != NULL && eigenschaft->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            name = eigenschaft->ausdruck->bezeichner.wert;
        }
    }

    char puffer[512];
    snprintf(puffer, sizeof(puffer),
        "»%.*s« kann schreiben, aber in »--modus schnell« und »klein« entfällt annahme(…) samt Aufruf. "
        "Das Ergebnis vorher binden: erg |= …. annahme(erg …).",
        (int)name.größe, name.daten);
    g64 länge = (g64)strlen(puffer);
    char* meldung = speicher->Anfordern(speicher, länge + 1);
    memcpy(meldung, puffer, (size_t)länge + 1);
    spf_diagnostik_melden_warnung(
        speicher, semantik->diagnostik, knoten->spanne, bis_text(meldung), SPF_FEHLER_KENNUNG_ANNAHME_WIRKUNG);
}

// INFO: die Verschachtelungstiefe ist durch den Ausdrucksparser begrenzt
static void
sem_annahme_wirkung_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->ausdruck == NULL)
    {
        return;
    }
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->binär.links);
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->binär.rechts);
            break;
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->unär.ausdruck);
            break;
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->klammer.ausdruck);
            break;
        case AST_KNOTEN_AUSDRUCK_INDEX:
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->index.basis);
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->index.index);
            break;
        case AST_KNOTEN_AUSDRUCK_REIHE:
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->reihe.min);
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->reihe.max);
            break;
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->eigenschaft.basis);
            break;
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            sem_annahme_aufruf_prüfen(speicher, semantik, knoten);
            sem_annahme_wirkung_prüfen(speicher, semantik, knoten->ausdruck->aufruf.basis);
            g32 anzahl = bis_feld_anzahl(knoten->ausdruck->aufruf.argumente);
            for (g32 i = 0; i < anzahl; ++i)
            {
                sem_annahme_wirkung_prüfen(
                    speicher, semantik, bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, i));
            }
        } break;
        default:
            break;
    }
}
