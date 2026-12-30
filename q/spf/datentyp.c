#include "spf/datentyp.h"
#include "bis/feld.h"
#include "spf/symbol.h"
#include "spf/zone.h"
#include <float.h>
#include <math.h>
#include <string.h>

SEM_datentyp_t*
sem_datentyp_voll(SEM_datentyp_t* dt)
{
    if (dt != NULL && !dt->ist_umgebung &&
        (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
         dt->art == SPF_DATENTYP_ART_VARIANTE) &&
        dt->symbol != NULL && dt->symbol->datentyp != NULL && dt->symbol->datentyp != dt &&
        dt->symbol->datentyp->art == dt->art && dt->symbol->datentyp->größe >= dt->größe)
    {
        return dt->symbol->datentyp;
    }
    return dt;
}

SEM_datentyp_variante_eintrag_t*
sem_variante_standardeintrag(SEM_datentyp_t* dt)
{
    dt = sem_datentyp_voll(dt);
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_VARIANTE || dt->variante.ist_nische ||
        bis_feld_anzahl(dt->variante.einträge) == 0)
    {
        return NULL;
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->variante.einträge); ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
        if (e->tag == 0)
        {
            return NULL;
        }
    }
    return bis_feld_zgr_element(dt->variante.einträge, 0);
}

// Ist null ein gültiger Wert für die Nutzdaten dieses Eintrags?
static w32
sem_variante_eintrag_nullbar(SEM_datentyp_variante_eintrag_t* e, w32 standards)
{
    if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        return sem_datentyp_nullbar(e->einzel_typ, standards);
    }
    for (g32 k = 0; e->art == SYN_VARIANTE_EINTRAG_TUPEL && k < bis_feld_anzahl(e->tupel_typen); ++k)
    {
        if (!sem_datentyp_nullbar(*(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k), standards))
        {
            return false;
        }
    }
    return e->art != SYN_VARIANTE_EINTRAG_FELDER || e->felder_schablone == NULL ||
        sem_datentyp_nullbar(e->felder_schablone, standards);
}

w32
sem_datentyp_nullbar(SEM_datentyp_t* dt, w32 standards)
{
    dt = sem_datentyp_voll(dt);
    if (dt == NULL)
    {
        return true;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_ZEIGER:
        case SPF_DATENTYP_ART_ROUTINE:
        case SPF_DATENTYP_ART_DYN:
            return false;
        case SPF_DATENTYP_ART_FELD: // eine Sicht (Anzahl < 0) ist genullt leer
            return dt->feld.anzahl <= 0 || sem_datentyp_nullbar(dt->feld.basis, standards);
        case SPF_DATENTYP_ART_SCHABLONE:
            if (dt->ist_umgebung)
            {
                return true; // ein neuer Wert trägt die `#umgebung`-Standards
            }
            for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                if (!(standards && e->standard != NULL) && !sem_datentyp_nullbar(e->datentyp, standards))
                {
                    return false;
                }
            }
            return true;
        case SPF_DATENTYP_ART_VEREINIGUNG:
            for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                if (!sem_datentyp_nullbar(e->datentyp, standards))
                {
                    return false;
                }
            }
            return true;
        case SPF_DATENTYP_ART_VARIANTE:
        {
            if (dt->variante.ist_nische || bis_feld_anzahl(dt->variante.einträge) == 0)
            {
                return true; // null ist die leere Variante
            }
            // Ohne Eintrag mit Kennzahl 0 gilt der erste Eintrag, samt Standards seiner Nutzdaten
            SEM_datentyp_variante_eintrag_t* erster = sem_variante_standardeintrag(dt);
            if (erster != NULL)
            {
                return sem_variante_eintrag_nullbar(erster, true);
            }
            for (g32 i = 0; i < bis_feld_anzahl(dt->variante.einträge); ++i)
            {
                SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
                if (e->tag == 0)
                {
                    return sem_variante_eintrag_nullbar(e, false);
                }
            }
            return true;
        }
        default:
            return true;
    }
}

g64
sem_datentyp_ausrichten(g64 wert, g64 ausrichtung)
{
    if (ausrichtung <= 1)
    {
        return wert;
    }

    g64 rest = wert % ausrichtung;
    return rest == 0 ? wert : (wert + (ausrichtung - rest));
}

SEM_datentyp_t*
sem_datentyp(BIS_speicher_t* speicher, g32 art, g64 größe, w32 ist_abgeschlossen, g32 merkmale)
{
    SEM_datentyp_t* erg = speicher->Anfordern(speicher, sizeof(SEM_datentyp_t));
    if (erg == NULL)
    {
        return NULL;
    }

    memset(erg, 0, sizeof(SEM_datentyp_t));
    erg->art = art;
    erg->status = ist_abgeschlossen ? SPF_DATENTYP_STATUS_BEHANDELT : SPF_DATENTYP_STATUS_UNBEHANDELT;
    erg->größe = größe;
    erg->ausrichtung = (größe > 0 && größe <= 16) ? größe : (größe > 16 ? 8 : 1);
    erg->ist_abgeschlossen = ist_abgeschlossen;
    erg->merkmale = merkmale;
    erg->symbol = NULL;
    erg->deklaration = NULL;

    return erg;
}

SEM_datentyp_t*
sem_datentyp_feld(BIS_speicher_t* speicher, SEM_datentyp_t* basis, SEM_datentyp_t* index)
{
    // Slice []T: { Zeiger (8 B), Laenge (8 B) } = 16 B, Ausrichtung 8
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_FELD, 16, true, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->ausrichtung = 8;
    erg->feld.basis = basis;
    erg->feld.index = index;
    erg->feld.anzahl = -1;

    return erg;
}

SEM_datentyp_t*
sem_datentyp_zeiger(BIS_speicher_t* speicher, SEM_datentyp_t* basis)
{
    g64 z_größe = (basis != NULL && basis->art == SPF_DATENTYP_ART_DYN) ? 16 : 8;
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_ZEIGER, z_größe, false, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->ausrichtung = 8;
    erg->zeiger.basis = basis;
    erg->zeiger.ist_mehrfach = false;
    return erg;
}

SEM_datentyp_t*
sem_datentyp_mehrfach_zeiger(BIS_speicher_t* speicher, SEM_datentyp_t* basis)
{
    SEM_datentyp_t* erg = sem_datentyp_zeiger(speicher, basis);
    if (erg != NULL)
    {
        erg->zeiger.ist_mehrfach = true;
    }
    return erg;
}

w32
sem_datentyp_ist_dyn_zeiger(SEM_datentyp_t* datentyp)
{
    return datentyp != NULL &&
           datentyp->art == SPF_DATENTYP_ART_ZEIGER &&
           datentyp->zeiger.basis != NULL &&
           datentyp->zeiger.basis->art == SPF_DATENTYP_ART_DYN;
}

SEM_datentyp_t*
sem_datentyp_schablone(BIS_speicher_t* speicher, SYN_knoten_t* deklaration)
{
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_SCHABLONE, 0, false, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->ausrichtung = 1;
    erg->deklaration = deklaration;
    erg->schablone.eigenschaften = bis_feld_zgr(speicher, sizeof(SEM_datentyp_schablone_eigenschaft_t));

    return erg;
}

SEM_datentyp_t*
sem_datentyp_vereinigung(BIS_speicher_t* speicher, SYN_knoten_t* deklaration)
{
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_VEREINIGUNG, 0, false, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->ausrichtung = 1;
    erg->deklaration = deklaration;
    erg->schablone.eigenschaften = bis_feld_zgr(speicher, sizeof(SEM_datentyp_schablone_eigenschaft_t));

    return erg;
}

SEM_datentyp_t*
sem_datentyp_routine(BIS_speicher_t* speicher, BIS_Feld(SEM_datentyp_t*) parameter,
    SEM_datentyp_t* rückgabe, SYN_knoten_t* deklaration)
{
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_ROUTINE, 8, true, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->ausrichtung = 8;
    erg->deklaration = deklaration;
    erg->routine.parameter = parameter;
    erg->routine.rückgabe = rückgabe;
    erg->routine.rückgaben = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    erg->routine.rückgabe_namen = bis_feld_zgr(speicher, sizeof(BIS_text_t));
    erg->routine.rückgabe_standards = bis_feld_zgr(speicher, sizeof(SYN_knoten_t*));

    return erg;
}

void
sem_routine_rückgaben_setzen(BIS_speicher_t* speicher, SEM_datentyp_t* routine, BIS_Feld(SEM_datentyp_t*) rückgaben)
{
    BIS_text_t leer = bis_text("");
    SYN_knoten_t* kein_standard = NULL;
    routine->routine.rückgaben = rückgaben;
    routine->routine.rückgabe_namen = bis_feld_zgr(speicher, sizeof(BIS_text_t));
    routine->routine.rückgabe_standards = bis_feld_zgr(speicher, sizeof(SYN_knoten_t*));
    for (g32 i = 0; i < bis_feld_anzahl(rückgaben); ++i)
    {
        bis_feld_zgr_hinzufügen(speicher, &routine->routine.rückgabe_namen, &leer);
        bis_feld_zgr_hinzufügen(speicher, &routine->routine.rückgabe_standards, &kein_standard);
    }
}

g32
sem_routine_rückgaben_anzahl(const SEM_datentyp_t* routine)
{
    g32 anzahl = bis_feld_anzahl(routine->routine.rückgaben);
    return anzahl > 1 ? anzahl : 1;
}

SEM_datentyp_t*
sem_routine_rückgabe(const SEM_datentyp_t* routine, g32 index)
{
    return bis_feld_anzahl(routine->routine.rückgaben) > 1
        ? *(SEM_datentyp_t**)bis_feld_zgr_element(routine->routine.rückgaben, index)
        : routine->routine.rückgabe;
}

SEM_datentyp_t*
sem_datentyp_variante(BIS_speicher_t* speicher, SEM_datentyp_t* tag_typ, SYN_knoten_t* deklaration)
{
    g64 tag_größe = (tag_typ != NULL && tag_typ->größe > 0) ? tag_typ->größe : 4;
    g64 tag_ausr = (tag_typ != NULL && tag_typ->ausrichtung > 0) ? tag_typ->ausrichtung : tag_größe;
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_VARIANTE, tag_größe, false, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->ausrichtung = tag_ausr;
    erg->deklaration = deklaration;
    erg->variante.tag_typ = tag_typ;
    erg->variante.hat_payload = false;
    erg->variante.payload_versatz = 0;
    erg->variante.einträge = bis_feld_zgr(speicher, sizeof(SEM_datentyp_variante_eintrag_t));

    return erg;
}

SEM_datentyp_t*
sem_datentyp_vertrag(BIS_speicher_t* speicher, SYN_knoten_t* deklaration)
{
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_VERTRAG, 0, false, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }

    erg->deklaration = deklaration;
    erg->vertrag.super_verträge = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    erg->vertrag.ober_tabellen = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    erg->vertrag.methoden = bis_feld_zgr(speicher, sizeof(SEM_datentyp_vertrag_methode_t));
    erg->vertrag.assoziierte_typen = bis_feld_zgr(speicher, sizeof(SEM_datentyp_vertrag_typ_t));
    erg->vertrag.assoziierte_konstanten = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    erg->vertrag.ist_objektsicher = true;
    return erg;
}

SEM_datentyp_t*
sem_datentyp_dyn(BIS_speicher_t* speicher, SEM_datentyp_t* vertrag)
{
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_DYN, 0, true, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }
    erg->dyn.vertrag = vertrag;
    return erg;
}

SEM_datentyp_t*
sem_datentyp_generik_param(BIS_speicher_t* speicher, BIS_text_t name, g32 index)
{
    SEM_datentyp_t* erg = sem_datentyp(speicher, SPF_DATENTYP_ART_GENERIK_PARAM, 8, true, SPF_DATENTYP_MERKMAL_0);
    if (erg == NULL)
    {
        return NULL;
    }
    erg->ausrichtung = 8;
    erg->generik_param.name = name;
    erg->generik_param.index = index;
    erg->generik_param.schranken = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    return erg;
}

SEM_datentyp_t*
sem_datentyp_ungültig(BIS_speicher_t* speicher, SYN_spezifizierung_t* spezifizierung)
{
    (void)spezifizierung;
    return sem_datentyp(speicher, SPF_DATENTYP_ART_UNGÜLTIG, 0, true, SPF_DATENTYP_MERKMAL_0);
}

w32
sem_datentyp_ist_arithmetisch(SEM_datentyp_t* datentyp)
{
    if (datentyp == NULL)
    {
        return false;
    }

    return (datentyp->merkmale & SPF_DATENTYP_MERKMAL_ARITHMETISCH) == SPF_DATENTYP_MERKMAL_ARITHMETISCH;
}

w32
sem_datentyp_ist_vorzeichenlos(SEM_datentyp_t* datentyp)
{
    if (datentyp == NULL)
    {
        return false;
    }

    return (datentyp->merkmale & SPF_DATENTYP_MERKMAL_VORZEICHENLOS) == SPF_DATENTYP_MERKMAL_VORZEICHENLOS;
}

w32
sem_datentyp_ist_ganzzahl(SEM_datentyp_t* datentyp)
{
    return datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL;
}

void
sem_datentyp_ausgeben(SEM_datentyp_t* datentyp, int32_t tiefe, FILE* ausgabe)
{
    (void)tiefe;
    if (datentyp == NULL || ausgabe == NULL)
    {
        return;
    }

    switch (datentyp->art)
    {
    #define X(N, W, B) case (N): fprintf(ausgabe, "%s", B); break;
        Datentyp_Art_Liste
    #undef X
    }
}

SEM_datentyp_schablone_eigenschaft_t*
sem_datentyp_schablone_eigenschaft(BIS_speicher_t* speicher, SEM_datentyp_t* datentyp, g64 versatz, BIS_text_t name)
{
    SEM_datentyp_schablone_eigenschaft_t* erg = speicher->Anfordern(speicher, sizeof(SEM_datentyp_schablone_eigenschaft_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->datentyp = datentyp;
    erg->versatz = versatz;
    erg->name = name;
    erg->ist_eingebettet = false;
    erg->standard = NULL;
    erg->marken = (BIS_feld_t){0};

    return erg;
}

w32
sem_datentyp_schablone_eigenschaft_hinzufügen(
    BIS_speicher_t* speicher,
    SEM_datentyp_t* schablone,
    SEM_datentyp_t* datentyp,
    g64 versatz,
    BIS_text_t name)
{
    if (speicher == NULL || schablone == NULL)
    {
        return false;
    }

    g32 anzahl_elemente = bis_feld_anzahl(schablone->schablone.eigenschaften);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(schablone->schablone.eigenschaften, i);
        if (bis_text_ist_gleich(e->name, name))
        {
            return false;
        }
    }

    SEM_datentyp_schablone_eigenschaft_t* eigenschaft = sem_datentyp_schablone_eigenschaft(
        speicher, datentyp, versatz, name);
    bis_feld_zgr_hinzufügen(speicher, &schablone->schablone.eigenschaften, eigenschaft);

    return true;
}

SEM_datentyp_variante_eintrag_t*
sem_datentyp_variante_eintrag(BIS_speicher_t* speicher, BIS_text_t name, SYN_variante_eintrag_art_e art, g64 tag)
{
    SEM_datentyp_variante_eintrag_t* erg = speicher->Anfordern(speicher, sizeof(SEM_datentyp_variante_eintrag_t));
    if (erg == NULL)
    {
        return NULL;
    }

    memset(erg, 0, sizeof(SEM_datentyp_variante_eintrag_t));
    erg->name = name;
    erg->art = art;
    erg->tag = tag;
    erg->payload_ausrichtung = 1;
    erg->tupel_typen = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    erg->tupel_versätze = bis_feld_zgr(speicher, sizeof(g64));

    return erg;
}

w32
sem_datentyp_variante_eintrag_hinzufügen(
    BIS_speicher_t* speicher,
    SEM_datentyp_t* variante,
    SEM_datentyp_variante_eintrag_t* eintrag)
{
    if (speicher == NULL || variante == NULL || eintrag == NULL)
    {
        return false;
    }

    g32 anzahl_elemente = bis_feld_anzahl(variante->variante.einträge);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(variante->variante.einträge, i);
        if (bis_text_ist_gleich(e->name, eintrag->name))
        {
            return false;
        }
    }

    bis_feld_zgr_hinzufügen(speicher, &variante->variante.einträge, eintrag);
    return true;
}

g32
sem_datentyp_variante_suchen(SEM_datentyp_t* variante, BIS_text_t name)
{
    if (variante == NULL || variante->art != SPF_DATENTYP_ART_VARIANTE)
    {
        return -1;
    }

    g32 anz = bis_feld_anzahl(variante->variante.einträge);
    for (g32 i = 0; i < anz; ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(variante->variante.einträge, i);
        if (e != NULL && bis_text_ist_gleich(e->name, name))
        {
            return i;
        }
    }

    return -1;
}

w32
sem_datentyp_ist_bündel(const SEM_datentyp_t* datentyp)
{
    return datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_BÜNDEL && !datentyp->bündel.ist_maske;
}

w32
sem_datentyp_ist_maske(const SEM_datentyp_t* datentyp)
{
    return datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_BÜNDEL && datentyp->bündel.ist_maske;
}

w32
sem_datentyp_ist_beliebig(const SEM_datentyp_t* datentyp)
{
    return datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_SCHABLONE && datentyp->deklaration != NULL &&
        datentyp->deklaration->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION &&
        datentyp->deklaration->deklaration != NULL && datentyp->deklaration->deklaration->ist_beliebig;
}

// Hinter einem Zeiger, in einem Feld und in der Signatur eines Routinenwerts wird nichts umgewandelt: Dort
// müssen die Typen dieselben Bytes gleich lesen, `G32` für `D32` genügt nicht (sss-a6ju)
static w32
sem_datentypen_gleiche_darstellung(SEM_datentyp_t* ziel, SEM_datentyp_t* quelle)
{
    if (ziel == NULL || quelle == NULL)
    {
        return false;
    }
    if (ziel->art == quelle->art)
    {
        switch (ziel->art)
        {
            case SPF_DATENTYP_ART_GANZE_ZAHL:
                return ziel->größe == quelle->größe &&
                    sem_datentyp_ist_vorzeichenlos(ziel) == sem_datentyp_ist_vorzeichenlos(quelle);
            case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
                return ziel->größe == quelle->größe;
            case SPF_DATENTYP_ART_FELD:
                // `[4]T` liegt an Ort und Stelle, `[]T` ist { daten; länge }
                return ziel->feld.anzahl == quelle->feld.anzahl &&
                    sem_datentypen_gleiche_darstellung(ziel->feld.basis, quelle->feld.basis);
            case SPF_DATENTYP_ART_BÜNDEL:
                return ziel->bündel.anzahl == quelle->bündel.anzahl &&
                    ziel->bündel.ist_maske == quelle->bündel.ist_maske &&
                    sem_datentypen_gleiche_darstellung(ziel->bündel.basis, quelle->bündel.basis);
            case SPF_DATENTYP_ART_SCHABLONE:
                // Ein anonymes Kompositum mit passenden Feldern kann anders angeordnet sein
                return ziel == quelle || (ziel->symbol != NULL && ziel->symbol == quelle->symbol);
            default:
                break;
        }
    }
    // Ungültige Typen lässt die Verträglichkeit durch, damit keine Folgefehler entstehen
    w32 vergleichbar = ziel->art == quelle->art || ziel->art == SPF_DATENTYP_ART_UNGÜLTIG ||
        quelle->art == SPF_DATENTYP_ART_UNGÜLTIG;
    return vergleichbar &&
        sem_datentypen_kompatibel(ziel, quelle, false) == SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
}

SEM_datentyp_kompatibilität_e
sem_datentypen_kompatibel(SEM_datentyp_t* ziel, SEM_datentyp_t* quelle, w32 implizit)
{
    if (ziel == NULL || quelle == NULL)
    {
        return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
    }

    // Poison-Type: verhindert Folgefehler-Kaskaden nach bereits gemeldeter Diagnose
    if (ziel->art == SPF_DATENTYP_ART_UNGÜLTIG || quelle->art == SPF_DATENTYP_ART_UNGÜLTIG)
    {
        return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
    }

    if (ziel == quelle)
    {
        return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
    }

    switch (ziel->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        {
            if (quelle->art == SPF_DATENTYP_ART_GANZE_ZAHL)
            {
                // Untypisierte Ganzzahl-Literale (z. B. `x | g8 = 5.`) passen in jeden Ganzzahltyp
                if ((quelle->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
                }

                w32 ziel_u = sem_datentyp_ist_vorzeichenlos(ziel);
                w32 quelle_u = sem_datentyp_ist_vorzeichenlos(quelle);

                if (ziel_u == quelle_u)
                {
                    return ziel->größe >= quelle->größe
                        ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                        : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                }

                // Vorzeichenlos -> groesseres Vorzeichenbehaftet (z. B. n8 -> g16) ist verlustfrei
                if (!ziel_u && quelle_u && ziel->größe > quelle->größe)
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
                }

                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            if (quelle->art == SPF_DATENTYP_ART_BOOL && implizit)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_IMPLIZIT;
            }

            if (quelle->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && implizit)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_MIT_DATENVERLUST;
            }

            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        {
            if (quelle->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
            {
                if ((quelle->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0 || ziel->größe >= quelle->größe)
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
                }
                return implizit
                    ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_MIT_DATENVERLUST
                    : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            if (quelle->art == SPF_DATENTYP_ART_GANZE_ZAHL)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_BOOL:
        {
            if (quelle->art == SPF_DATENTYP_ART_BOOL)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }
            if (quelle->art == SPF_DATENTYP_ART_GANZE_ZAHL && implizit)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL_IMPLIZIT;
            }
            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_TEXT:
        case SPF_DATENTYP_ART_CODE:
        {
            return quelle->art == ziel->art
                ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_EINHEIT:
        {
            return quelle->art == SPF_DATENTYP_ART_EINHEIT
                ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_ZEIGER:
        {
            if (quelle->art != SPF_DATENTYP_ART_ZEIGER)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            SEM_datentyp_t* ziel_basis = ziel->zeiger.basis;
            SEM_datentyp_t* quelle_basis = quelle->zeiger.basis;
            if (ziel_basis == NULL || quelle_basis == NULL)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

                    // Untypisierter Zeiger (*einheit) ist in beide Richtungen kompatibel
            if (ziel_basis->art == SPF_DATENTYP_ART_EINHEIT || quelle_basis->art == SPF_DATENTYP_ART_EINHEIT)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            // Einzel-Zeiger (*T) und Mehrfach-Zeiger ([*]T) sind strikt getrennt
            if (ziel->zeiger.ist_mehrfach != quelle->zeiger.ist_mehrfach)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            return sem_datentypen_gleiche_darstellung(ziel_basis, quelle_basis)
                ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_FELD:
        {
            if (quelle->art != SPF_DATENTYP_ART_FELD)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            if (ziel->feld.anzahl >= 0 && ziel->feld.anzahl != quelle->feld.anzahl)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            return sem_datentypen_gleiche_darstellung(ziel->feld.basis, quelle->feld.basis)
                ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_BÜNDEL:
        {
            return quelle->art == SPF_DATENTYP_ART_BÜNDEL && sem_datentypen_gleiche_darstellung(ziel, quelle)
                ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_ROUTINE:
        {
            // Ein C-Funktionszeiger und ein SSS-Routinenwert rufen sich verschieden auf
            if (quelle->art != SPF_DATENTYP_ART_ROUTINE || quelle->routine.ist_c != ziel->routine.ist_c)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            g32 z_anzahl = bis_feld_anzahl(ziel->routine.parameter);
            g32 q_anzahl = bis_feld_anzahl(quelle->routine.parameter);
            if (z_anzahl != q_anzahl)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            for (g32 i = 0; i < z_anzahl; ++i)
            {
                SEM_datentyp_t* z_param = *(SEM_datentyp_t**)bis_feld_zgr_element(ziel->routine.parameter, i);
                SEM_datentyp_t* q_param = *(SEM_datentyp_t**)bis_feld_zgr_element(quelle->routine.parameter, i);
                if (!sem_datentypen_gleiche_darstellung(z_param, q_param))
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                }
            }

            g32 rückgaben = sem_routine_rückgaben_anzahl(ziel);
            if (rückgaben != sem_routine_rückgaben_anzahl(quelle))
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }
            for (g32 i = 0; i < rückgaben; ++i)
            {
                SEM_datentyp_t* z_rückgabe = sem_routine_rückgabe(ziel, i);
                SEM_datentyp_t* q_rückgabe = sem_routine_rückgabe(quelle, i);
                if ((z_rückgabe != NULL || q_rückgabe != NULL) &&
                    !sem_datentypen_gleiche_darstellung(z_rückgabe, q_rückgabe))
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                }
            }
            return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
        }

        case SPF_DATENTYP_ART_VARIANTE:
        {
            if (quelle->art != SPF_DATENTYP_ART_VARIANTE)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            if (ziel->symbol != NULL && quelle->symbol == ziel->symbol)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_SCHABLONE:
        {
            if (quelle->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            if (ziel->symbol != NULL && quelle->symbol == ziel->symbol)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            // Strukturelle Kompatibilitaet fuer anonyme Komposita; `Beliebig` lässt sich so nicht bauen
            if ((quelle->merkmale & SPF_DATENTYP_MERKMAL_ANONYM) != 0 && !sem_datentyp_ist_beliebig(ziel) &&
                ziel->symbol != NULL && ziel->symbol->zone != NULL)
            {
                g32 anzahl_elemente = bis_feld_anzahl(quelle->schablone.eigenschaften);
                for (g32 i = 0; i < anzahl_elemente; ++i)
                {
                    SEM_datentyp_schablone_eigenschaft_t* eigenschaft = bis_feld_zgr_element(quelle->schablone.eigenschaften, i);
                    SEM_symbol_t* ziel_feld = spf_sem_zone_symbol_suchen(ziel->symbol->zone, eigenschaft->name, false);
                    if (ziel_feld == NULL)
                    {
                        return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                    }
                    if (eigenschaft->datentyp != NULL && ziel_feld->datentyp != NULL &&
                        !sem_datentypen_kompatibel(ziel_feld->datentyp, eigenschaft->datentyp, false))
                    {
                        return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                    }
                }
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            if (quelle->art == SPF_DATENTYP_ART_VEREINIGUNG)
            {
                if (ziel->symbol != NULL && quelle->symbol == ziel->symbol)
                {
                    return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
                }
                return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
            }

            // Anonymes Kompositum mit hoechstens einem Feld fuer eine Vereinigung
            if (quelle->art == SPF_DATENTYP_ART_SCHABLONE &&
                (quelle->merkmale & SPF_DATENTYP_MERKMAL_ANONYM) != 0 &&
                ziel->symbol != NULL && ziel->symbol->zone != NULL &&
                bis_feld_anzahl(quelle->schablone.eigenschaften) <= 1)
            {
                g32 anzahl_elemente = bis_feld_anzahl(quelle->schablone.eigenschaften);
                for (g32 i = 0; i < anzahl_elemente; ++i)
                {
                    SEM_datentyp_schablone_eigenschaft_t* eigenschaft = bis_feld_zgr_element(quelle->schablone.eigenschaften, i);
                    SEM_symbol_t* ziel_feld = spf_sem_zone_symbol_suchen(ziel->symbol->zone, eigenschaft->name, false);
                    if (ziel_feld == NULL)
                    {
                        return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                    }
                    if (eigenschaft->datentyp != NULL && ziel_feld->datentyp != NULL &&
                        !sem_datentypen_kompatibel(ziel_feld->datentyp, eigenschaft->datentyp, false))
                    {
                        return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
                    }
                }
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }

            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_DYN:
        {
            if (quelle->art == SPF_DATENTYP_ART_DYN && ziel->dyn.vertrag == quelle->dyn.vertrag)
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }
            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_VERTRAG:
        {
            return (quelle->art == SPF_DATENTYP_ART_VERTRAG && ziel == quelle)
                ? SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL
                : SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        case SPF_DATENTYP_ART_GENERIK_PARAM:
        {
            if (quelle->art == SPF_DATENTYP_ART_GENERIK_PARAM &&
                bis_text_ist_gleich(ziel->generik_param.name, quelle->generik_param.name))
            {
                return SPF_DATENTYP_KOMPATIBILITÄT_KOMPATIBEL;
            }
            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
        }

        default:
            return SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL;
    }
}

static void
sem_typkonst_eintragen(SEM_typkonst_t* ausgabe, g32 kapazität, g32* anzahl, SEM_typkonst_t eintrag)
{
    if (*anzahl < kapazität)
    {
        ausgabe[*anzahl] = eintrag;
    }
    *anzahl += 1;
}

g32
sem_typkonstanten_auflisten(const SEM_datentyp_t* datentyp, SEM_typkonst_t* ausgabe, g32 kapazität)
{
    if (datentyp == NULL || (datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
    {
        return 0;
    }

    g32 anzahl = 0;

    if (datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL)
    {
        w32 vorzeichenlos = (datentyp->merkmale & SPF_DATENTYP_MERKMAL_VORZEICHENLOS) != 0;
        switch (datentyp->größe)
        {
            case 1:
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MIN"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 0 : -128,
                    .beschreibung = "Kleinster darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MAX"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 255 : 127,
                    .beschreibung = "Größter darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                    .unten = 8,
                    .beschreibung = "Bitbreite des Typs.",
                });
                break;

            case 2:
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MIN"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 0 : -32768,
                    .beschreibung = "Kleinster darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MAX"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 65535 : 32767,
                    .beschreibung = "Größter darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                    .unten = 16,
                    .beschreibung = "Bitbreite des Typs.",
                });
                break;

            case 4:
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MIN"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 0 : -2147483648LL,
                    .beschreibung = "Kleinster darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MAX"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 4294967295LL : 2147483647LL,
                    .beschreibung = "Größter darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                    .unten = 32,
                    .beschreibung = "Bitbreite des Typs.",
                });
                break;

            case 8:
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MIN"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? 0 : INT64_MIN,
                    .beschreibung = "Kleinster darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MAX"), .art = SPF_TYPKONST_GANZ,
                    .unten = vorzeichenlos ? (g64)UINT64_MAX : INT64_MAX,
                    .beschreibung = "Größter darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                    .unten = 64,
                    .beschreibung = "Bitbreite des Typs.",
                });
                break;

            case 16:
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MIN"), .art = SPF_TYPKONST_GANZ128,
                    .unten = 0,
                    .oben = vorzeichenlos ? 0 : INT64_MIN,
                    .beschreibung = "Kleinster darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("MAX"), .art = SPF_TYPKONST_GANZ128,
                    .unten = (g64)UINT64_MAX,
                    .oben = vorzeichenlos ? (g64)UINT64_MAX : INT64_MAX,
                    .beschreibung = "Größter darstellbarer Wert.",
                });
                sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                    .name = bis_text("BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                    .unten = 128,
                    .beschreibung = "Bitbreite des Typs.",
                });
                break;

            default:
                break;
        }
    }
    else if (datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
    {
        if (datentyp->größe == 4 || datentyp->größe == 8)
        {
            w32 ist_32 = datentyp->größe == 4;
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("MIN"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = ist_32 ? -(d64)FLT_MAX : -DBL_MAX,
                .beschreibung = "Kleinster endlicher darstellbarer Wert.",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("MAX"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = ist_32 ? (d64)FLT_MAX : DBL_MAX,
                .beschreibung = "Größter endlicher darstellbarer Wert.",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("MIN_POSITIV"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = ist_32 ? (d64)FLT_MIN : DBL_MIN,
                .beschreibung = "Kleinster positiver normaler Wert.",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("EPSILON"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = ist_32 ? (d64)FLT_EPSILON : DBL_EPSILON,
                .beschreibung = "Abstand von 1,0 zum nächstgrößeren darstellbaren Wert.",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("UNENDLICH"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = (d64)INFINITY,
                .beschreibung = "Positiv Unendlich (+∞).",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("NEG_UNENDLICH"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = -(d64)INFINITY,
                .beschreibung = "Negativ Unendlich (−∞).",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("NAN"), .art = SPF_TYPKONST_DEZIMAL,
                .dezimal = (d64)NAN,
                .beschreibung = "Keine Zahl (stilles IEEE-754-NaN).",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                .unten = ist_32 ? 32 : 64,
                .beschreibung = "Bitbreite des Typs.",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("MANTISSE_BITS"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                .unten = ist_32 ? 24 : 53,
                .beschreibung = "Signifikante Bits der Mantisse (inkl. implizitem Bit).",
            });
            sem_typkonst_eintragen(ausgabe, kapazität, &anzahl, (SEM_typkonst_t){
                .name = bis_text("STELLEN"), .art = SPF_TYPKONST_GANZ, .typ_ist_n64 = true,
                .unten = ist_32 ? FLT_DIG : DBL_DIG,
                .beschreibung = "Garantierte signifikante Dezimalstellen.",
            });
        }
    }

    return anzahl;
}

w32
sem_typkonstante_suchen(const SEM_datentyp_t* datentyp, BIS_text_t name, SEM_typkonst_t* erg)
{
    SEM_typkonst_t liste[16];
    g32 anzahl = sem_typkonstanten_auflisten(datentyp, liste, 16);
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (bis_text_ist_gleich(liste[i].name, name))
        {
            if (erg != NULL)
            {
                *erg = liste[i];
            }
            return true;
        }
    }
    return false;
}
