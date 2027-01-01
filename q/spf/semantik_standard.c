// Feldstandards: gelten bei jeder Standardinitialisierung einer Schablone und
// müssen deshalb zur Erstellungszeit feststehen. Angewendet werden sie in der Absenkung.

static w32
sem_ist_erstellungszeit_wert(SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->ausdruck == NULL)
    {
        return false;
    }

    SYN_ausdruck_t* a = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        case AST_KNOTEN_AUSDRUCK_TEXT:
        case AST_KNOTEN_AUSDRUCK_EINBETTEN:
        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
        case AST_KNOTEN_AUSDRUCK_UNGÜLTIG: // bereits gemeldet
            return true;

        case AST_KNOTEN_AUSDRUCK_CODE:
            for (g32 i = 0; i < bis_feld_anzahl(a->code->lücken); ++i)
            {
                const SYN_code_lücke_t* l = bis_feld_zgr_element(a->code->lücken, i);
                if (!sem_ist_erstellungszeit_wert(semantik, l->ausdruck))
                {
                    return false;
                }
            }
            return true;

        case AST_KNOTEN_AUSDRUCK_ROUTINE:
            return a->routine.closure_typ == NULL;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            SEM_symbol_t* s = knoten->symbol;
            return s == NULL || s->hat_konst_wert || s->konst_ausdruck != NULL || s->art == SYM_ROUTINE ||
                s == semantik->typen.symbol_wahr || s == semantik->typen.symbol_unwahr ||
                s == semantik->typen.symbol_nichts;
        }

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            if (knoten->wert != NULL)
            {
                return true;
            }
            SEM_symbol_t* s = knoten->symbol;
            if (s != NULL && (s->hat_konst_wert || s->konst_ausdruck != NULL || s->art == SYM_ROUTINE))
            {
                return true;
            }
            // Einheitsvariante: `Fehler/KeinFehler`
            SYN_knoten_t* basis = a->eigenschaft.basis;
            return basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP &&
                basis->datentyp != NULL && basis->datentyp->art == SPF_DATENTYP_ART_VARIANTE;
        }

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            if (a->aufruf.rechenschritt != NULL)
            {
                return sem_ist_erstellungszeit_wert(semantik, a->aufruf.rechenschritt);
            }
            // Variante mit Nutzdaten: `/Grün(5)`, `Farbe/Grün(5)`
            if (a->aufruf.basis != NULL && Datentyp_Gültig(knoten->datentyp) &&
                knoten->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
                (a->aufruf.basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ ||
                 (a->aufruf.basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
                  a->aufruf.basis->ausdruck->eigenschaft.basis->symbol != NULL &&
                  a->aufruf.basis->ausdruck->eigenschaft.basis->symbol->art == SYM_DATENTYP &&
                  a->aufruf.aufgelöste_routine == NULL)))
            {
                for (g32 i = 0; i < bis_feld_anzahl(a->aufruf.argumente); ++i)
                {
                    if (!sem_ist_erstellungszeit_wert(semantik, bis_feld_zgr_element(a->aufruf.argumente, i)))
                    {
                        return false;
                    }
                }
                return true;
            }
            // Skalare Typumwandlung einer Konstante: `N64(G64/MAX)`, `D32(G32/MAX)`
            SYN_knoten_t* basis = a->aufruf.basis;
            if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP &&
                basis->datentyp != NULL &&
                (basis->datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL ||
                 basis->datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
                 basis->datentyp->art == SPF_DATENTYP_ART_BOOL) &&
                bis_feld_anzahl(a->aufruf.argumente) == 1)
            {
                SYN_knoten_t* arg = bis_feld_zgr_element(a->aufruf.argumente, 0);
                return sem_ist_erstellungszeit_wert(semantik, arg);
            }
            return false;
        }

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return sem_ist_erstellungszeit_wert(semantik, a->klammer.ausdruck);

        case AST_KNOTEN_AUSDRUCK_UNÄR:
            return a->unär.op != AST_AUSDRUCK_UNÄR_ADRESSE && a->unär.op != AST_AUSDRUCK_UNÄR_DEREF &&
                sem_ist_erstellungszeit_wert(semantik, a->unär.ausdruck);

        case AST_KNOTEN_AUSDRUCK_BINÄR:
            return sem_ist_erstellungszeit_wert(semantik, a->binär.links) &&
                sem_ist_erstellungszeit_wert(semantik, a->binär.rechts);

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
            return a->variante_konstrukt.kompositum == NULL ||
                sem_ist_erstellungszeit_wert(semantik, a->variante_konstrukt.kompositum);

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(a->kompositum.eigenschaften, i);
                if (e != NULL && !sem_ist_erstellungszeit_wert(semantik, e->ausdruck))
                {
                    return false;
                }
            }
            return true;
        }

        default:
            return false;
    }
}

// Hängt den Standard der Felddeklaration an das zuletzt hinzugefügte Feld
static void
sem_feldstandard_übernehmen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, SYN_knoten_t* eigenschaft, w32 melden)
{
    SYN_knoten_t* standard = eigenschaft->deklaration->initialisierung;
    if (standard == NULL || !syn_ausdruck_gültig(standard) || standard->art == AST_KNOTEN_AUSDRUCK_UNDEFINIERT)
    {
        return;
    }

    if (!sem_ist_erstellungszeit_wert(semantik, standard))
    {
        if (melden)
        {
            spf_diagnostik_melden_fehler_feldstandard(speicher, semantik->diagnostik, standard->spanne);
        }
        return;
    }

    g32 letztes = bis_feld_anzahl(datentyp->schablone.eigenschaften) - 1;
    SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(datentyp->schablone.eigenschaften, letztes);
    e->standard = standard;
}
