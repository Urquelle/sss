#include "spf/comptime.h"

#include "bis/segment_feld.h"
#include "bis/wert.h"
#include "spf/fehler.h"
#include "spf/senker.h"
#include "spf/vm.h"

#include <stdio.h>
#include <string.h>

typedef BIS_SegmentFeld(SYN_knoten_t*) SPF_comptime_liste_t;

static void comptime_knoten_sammeln(BIS_speicher_t* speicher, SYN_knoten_t* knoten, SPF_comptime_liste_t* liste);

static void
comptime_feld_sammeln(BIS_speicher_t* speicher, BIS_feld_t feld, SPF_comptime_liste_t* liste)
{
    g32 anz = bis_feld_anzahl(feld);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(feld, i);
        comptime_knoten_sammeln(speicher, k, liste);
    }
}

static void
comptime_knoten_sammeln(BIS_speicher_t* speicher, SYN_knoten_t* knoten, SPF_comptime_liste_t* liste)
{
    if (knoten == NULL)
    {
        return;
    }

    switch (knoten->kategorie)
    {
        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
        {
            if (knoten->anweisung == NULL) return;
            SYN_anweisung_t* a = knoten->anweisung;
            switch (knoten->art)
            {
                case AST_KNOTEN_ANWEISUNG_BLOCK:
                    comptime_feld_sammeln(speicher, a->block.anweisungen, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_DEKLARATION:
                    comptime_knoten_sammeln(speicher, a->deklaration.deklaration, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
                    comptime_knoten_sammeln(speicher, a->zuweisung.links, liste);
                    comptime_knoten_sammeln(speicher, a->zuweisung.rechts, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_WENN:
                    comptime_knoten_sammeln(speicher, a->wenn.bedingung, liste);
                    comptime_knoten_sammeln(speicher, a->wenn.rumpf, liste);
                    comptime_knoten_sammeln(speicher, a->wenn.alternative, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_FÜR:
                    comptime_knoten_sammeln(speicher, a->für.bedingung, liste);
                    comptime_knoten_sammeln(speicher, a->für.rumpf, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_SOLANGE:
                    comptime_knoten_sammeln(speicher, a->solange.bedingung, liste);
                    comptime_knoten_sammeln(speicher, a->solange.rumpf, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_WEICHE:
                {
                    comptime_knoten_sammeln(speicher, a->weiche.ausdruck, liste);
                    g32 m_anz = bis_feld_anzahl(a->weiche.muster);
                    for (g32 i = 0; i < m_anz; ++i)
                    {
                        SYN_muster_t* m = bis_feld_zgr_element(a->weiche.muster, i);
                        if (m != NULL)
                        {
                            comptime_knoten_sammeln(speicher, m->wächter, liste);
                            comptime_knoten_sammeln(speicher, m->anweisung, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_ANWEISUNG_WERT:
                    comptime_knoten_sammeln(speicher, a->wert.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_RES:
                {
                    comptime_knoten_sammeln(speicher, a->res.ausdruck, liste);
                    g32 e_anz = bis_feld_anzahl(a->res.einträge);
                    for (g32 i = 0; i < e_anz; ++i)
                    {
                        SYN_ergo_eintrag_t* e = bis_feld_zgr_element(a->res.einträge, i);
                        if (e != NULL)
                        {
                            comptime_knoten_sammeln(speicher, e->ausdruck, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
                    comptime_knoten_sammeln(speicher, a->mehrfach_bindung.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
                    comptime_knoten_sammeln(speicher, a->ausdruck.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSGABE:
                    comptime_knoten_sammeln(speicher, a->ausgabe.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_FINAL:
                    comptime_knoten_sammeln(speicher, a->final.anweisung, liste);
                    break;
                default:
                    break;
            }
        } break;

        case AST_KNOTEN_KATEGORIE_DEKLARATION:
        {
            if (knoten->deklaration == NULL) return;
            SYN_deklaration_t* d = knoten->deklaration;
            comptime_knoten_sammeln(speicher, d->spezifizierung, liste);
            comptime_knoten_sammeln(speicher, d->initialisierung, liste);
            if (knoten->art == AST_KNOTEN_DEKLARATION_ROUTINE)
            {
                comptime_knoten_sammeln(speicher, d->routine.ausdruck, liste);
            }
        } break;

        case AST_KNOTEN_KATEGORIE_AUSDRUCK:
        {
            if (knoten->ausdruck == NULL) return;
            SYN_ausdruck_t* e = knoten->ausdruck;
            switch (knoten->art)
            {
                case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
                    // Post-Order: innere #! vor aeusserem #! aufloesen
                    comptime_knoten_sammeln(speicher, e->ausführen.ausdruck, liste);
                    bis_sf_hinzufügen(speicher, liste, knoten);
                    break;
                case AST_KNOTEN_AUSDRUCK_BINÄR:
                    comptime_knoten_sammeln(speicher, e->binär.links, liste);
                    comptime_knoten_sammeln(speicher, e->binär.rechts, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_UNÄR:
                    comptime_knoten_sammeln(speicher, e->unär.ausdruck, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_KLAMMER:
                    comptime_knoten_sammeln(speicher, e->klammer.ausdruck, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_INDEX:
                    comptime_knoten_sammeln(speicher, e->index.basis, liste);
                    comptime_knoten_sammeln(speicher, e->index.index, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
                    comptime_knoten_sammeln(speicher, e->eigenschaft.basis, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
                    comptime_knoten_sammeln(speicher, e->variante_konstrukt.kompositum, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIADISCH:
                    comptime_feld_sammeln(speicher, e->variadisch.elemente, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
                    comptime_knoten_sammeln(speicher, e->oder_ergo.ausdruck, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_WEICHE:
                {
                    comptime_knoten_sammeln(speicher, e->weiche.ausdruck, liste);
                    g32 m_anz = bis_feld_anzahl(e->weiche.muster);
                    for (g32 i = 0; i < m_anz; ++i)
                    {
                        SYN_muster_t* m = bis_feld_zgr_element(e->weiche.muster, i);
                        if (m != NULL)
                        {
                            comptime_knoten_sammeln(speicher, m->wächter, liste);
                            comptime_knoten_sammeln(speicher, m->anweisung, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_AUSDRUCK_AUFRUF:
                    comptime_knoten_sammeln(speicher, e->aufruf.basis, liste);
                    comptime_feld_sammeln(speicher, e->aufruf.argumente, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_REIHE:
                    comptime_knoten_sammeln(speicher, e->reihe.min, liste);
                    comptime_knoten_sammeln(speicher, e->reihe.max, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
                {
                    g32 k_anz = bis_feld_anzahl(e->kompositum.eigenschaften);
                    for (g32 i = 0; i < k_anz; ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* ke =
                            bis_feld_zgr_element(e->kompositum.eigenschaften, i);
                        if (ke != NULL)
                        {
                            comptime_knoten_sammeln(speicher, ke->ausdruck, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_AUSDRUCK_ROUTINE:
                    comptime_feld_sammeln(speicher, e->routine.parameter, liste);
                    comptime_knoten_sammeln(speicher, e->routine.rumpf, liste);
                    break;
                default:
                    break;
            }
        } break;

        default:
            break;
    }
}

w32
spf_comptime_ausführen(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik,
    SPF_comptime_optionen_t optionen)
{
    if (speicher == NULL || asb == NULL)
    {
        return false;
    }

    SPF_diagnostik_t* diag = semantik != NULL ? semantik->diagnostik : spf_diagnostik(speicher);

    if (spf_schöpfer_comptime_begonnen(schöpfer, asb->dateiname, asb, semantik, diag) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return false;
    }

    SPF_comptime_liste_t arbeitsliste = {0};
    bis_sf_init(&arbeitsliste);
    comptime_feld_sammeln(speicher, asb->anweisungen, &arbeitsliste);

    n64 anzahl = bis_sf_anzahl(&arbeitsliste);
    if (anzahl == 0)
    {
        spf_schöpfer_comptime_beendet(schöpfer, asb->dateiname, asb, semantik, true, diag);
        return true;
    }

    SPF_backend_t vm = spf_vm_backend();
    SPF_backend_optionen_t vm_opt = {
        .max_schritte = optionen.max_schritte > 0 ? optionen.max_schritte : SPF_COMPTIME_STANDARD_FUEL,
        .speicher_größe = 0,
        .ausgabe = optionen.ausgabe,
        .ausgabe_puffer = optionen.ausgabe_puffer,
    };

    w32 alles_ok = true;

    for (n64 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* k = bis_sf_wert(&arbeitsliste, i);
        if (k == NULL || k->ausdruck == NULL || k->ausdruck->ausführen.ausdruck == NULL)
        {
            continue;
        }
        if (k->wert != NULL)
        {
            continue; // Bereits gefaltet
        }

        // Aktuellen Stand senken (bereits gefaltete innere #! stehen als Konstanten bereit)
        SPF_senker_t* senker = spf_senker_erstellen(speicher);
        spf_senker_init(speicher, senker, schöpfer, asb, semantik);
        SPF_ir_modul_t* modul = spf_senker_ausführen(senker);

        char r_name_buf[64];
        snprintf(r_name_buf, sizeof(r_name_buf), "__comptime_%llu", (unsigned long long)i);
        char* r_name_kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(r_name_buf) + 1);
        strcpy(r_name_kopie, r_name_buf);
        BIS_text_t r_name = bis_text(r_name_kopie);

        SPF_ir_routine_t* r = spf_senker_ausdruck_routine_hinzufügen(
            senker, r_name, k->ausdruck->ausführen.ausdruck);
        if (r == NULL)
        {
            alles_ok = false;
            continue;
        }

        void* artefakt = vm.Übersetzen(speicher, modul, diag);
        if (artefakt == NULL)
        {
            alles_ok = false;
            continue;
        }

        SPF_backend_ergebnis_t erg = vm.Ausführen(speicher, artefakt, r_name, vm_opt);
        if (!erg.erfolgreich)
        {
            char meldung[256];
            snprintf(meldung, sizeof(meldung), "Erstellungszeit-Ausführung (#!) fehlgeschlagen: %.*s",
                (int)erg.fehler_text.größe, erg.fehler_text.daten != NULL ? erg.fehler_text.daten : "Unbekannter Fehler");
            char* m_kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(meldung) + 1);
            strcpy(m_kopie, meldung);
            SPF_fehler_t* f = spf_fehler(speicher, bis_text(m_kopie), SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST);
            spf_diagnostik_melden_fehler(speicher, diag, k->spanne, f);
            alles_ok = false;
            continue;
        }

        // Ergebnis als konstanten BIS_wert_t im AST ablegen
        if (erg.rückgabe_typ == SPF_IR_TYP_BOOL)
        {
            k->wert = bis_wert_w32(speicher, erg.rückgabe_ganz != 0);
        }
        else if (spf_ir_typ_ist_dezimal(erg.rückgabe_typ))
        {
            k->wert = bis_wert_d64(speicher, erg.rückgabe_dezimal);
        }
        else if (erg.rückgabe_typ == SPF_IR_TYP_TEXT)
        {
            char* tk = (char*)speicher->Anfordern(speicher, erg.rückgabe_text.größe + 1);
            if (erg.rückgabe_text.größe > 0)
            {
                memcpy(tk, erg.rückgabe_text.daten, (size_t)erg.rückgabe_text.größe);
            }
            tk[erg.rückgabe_text.größe] = '\0';
            k->wert = bis_wert_text(speicher, bis_text(tk));
        }
        else if (erg.rückgabe_typ != SPF_IR_TYP_EINHEIT)
        {
            k->wert = bis_wert_g64(speicher, erg.rückgabe_ganz);
            if (spf_ir_typ_ist_128(erg.rückgabe_typ))
            {
                k->wert->wert_128.oben = erg.rückgabe_hoch;
            }
        }
    }

    spf_schöpfer_comptime_beendet(schöpfer, asb->dateiname, asb, semantik, alles_ok, diag);
    return alles_ok;
}
