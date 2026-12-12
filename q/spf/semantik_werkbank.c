// `bank/Abonniere(behandle; &zustand)` (k/workbench.md): eingebunden von spf/semantik.c.
// Methoden mit eigenen Typparametern gibt es nicht; den Typ des Zustands prüft deshalb der Ersteller selbst.

static void
sem_werkbank_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* meldung)
{
    spf_diagnostik_melden_fehler_vertrag(speicher, semantik->diagnostik, spanne, bis_text((char*)meldung));
}

// `signatur` ist die von »Abonniere« in std/ersteller.sss: (*Werkbank; (*N8; Ereignis) -> Antwort; *N8).
// An die Stelle von `*N8` tritt der Zeigertyp des übergebenen Zustands.
static void
sem_werkbank_abonniere_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* signatur)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    knoten->datentyp = semantik->typen.einheit;
    if (bis_feld_anzahl(aufruf->aufruf.argumente) != 2 || signatur == NULL ||
        bis_feld_anzahl(signatur->routine.parameter) != 3)
    {
        sem_werkbank_melden(speicher, semantik, knoten->spanne,
            "»Abonniere« erwartet eine Routine und einen Zeiger auf ihren Zustand: »Abonniere(Behandle; &zustand)«.");
        return;
    }
    SEM_datentyp_t* muster = *(SEM_datentyp_t**)bis_feld_zgr_element(signatur->routine.parameter, 1);
    SYN_knoten_t* behandle = bis_feld_zgr_element(aufruf->aufruf.argumente, 0);
    SYN_knoten_t* zustand = bis_feld_zgr_element(aufruf->aufruf.argumente, 1);

    sem_ausdruck_analysieren(speicher, semantik, zustand, NULL);
    if (!Datentyp_Gültig(zustand->datentyp))
    {
        return;
    }
    if (zustand->datentyp->art != SPF_DATENTYP_ART_ZEIGER)
    {
        sem_werkbank_melden(speicher, semantik, zustand->spanne,
            "Der Zustand eines Abos ist ein Zeiger: »&name«.");
        return;
    }
    if (muster == NULL || muster->art != SPF_DATENTYP_ART_ROUTINE ||
        bis_feld_anzahl(muster->routine.parameter) != 2)
    {
        return;
    }

    BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    bis_feld_zgr_hinzufügen(speicher, &parameter, &zustand->datentyp);
    bis_feld_zgr_hinzufügen(
        speicher, &parameter, (SEM_datentyp_t**)bis_feld_zgr_element(muster->routine.parameter, 1));
    SEM_datentyp_t* erwartet = sem_datentyp_routine(speicher, parameter, muster->routine.rückgabe, NULL);

    sem_ausdruck_analysieren(speicher, semantik, behandle, erwartet);
    if (Datentyp_Gültig(behandle->datentyp) &&
        !sem_typ_kompatibel_mit_dyn(semantik, erwartet, behandle->datentyp, false))
    {
        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
            speicher, semantik->diagnostik, behandle->spanne, erwartet, behandle->datentyp);
    }
}
