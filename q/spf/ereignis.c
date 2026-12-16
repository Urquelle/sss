#include "spf/ereignis.h"

#include "bis/bs.h"

#include <string.h>

SPF_ereignis_t*
spf_ereignis_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_ereignis_t* erg = speicher->Anfordern(speicher, (g64)sizeof(SPF_ereignis_t));
    if (erg == NULL)
    {
        return NULL;
    }

    memset(erg, 0, sizeof(SPF_ereignis_t));
    erg->art = SPF_EREIGNIS_ART_UNBEKANNT;
    erg->zeitstempel_ns = 0; // setzt der Schöpfer beim Benachrichtigen (Ersteller-Uhr)
    erg->quelle = bis_text("");

    return erg;
}

void
spf_ereignis_init(SPF_ereignis_t* ereignis, n32 art, BIS_text_t quelle)
{
    if (ereignis == NULL)
    {
        return;
    }

    ereignis->art = art;
    ereignis->quelle = quelle;
}

SPF_ereignis_t*
spf_ereignis_lex_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN, quelle);
    return erg;
}

SPF_ereignis_t*
spf_ereignis_lex_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET, quelle);
    return erg;
}

SPF_ereignis_t*
spf_ereignis_glied_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SPF_glied_t* glied)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_GLIED_ERSTELLT, quelle);
        erg->glied_erstellt.glied = glied;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_syntax_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN, quelle);
    return erg;
}

SPF_ereignis_t*
spf_ereignis_syntax_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, SYN_asb_t* asb)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET, quelle);
        erg->syntax.asb = asb;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_syntax_knoten_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SYN_knoten_t* knoten)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_SYNTAX_KNOTEN_ERSTELLT, quelle);
        erg->syntax_knoten_erstellt.knoten = knoten;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_semantik_analyse_begonnen(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SEM_t* semantik,
    SYN_asb_t* asb)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN, quelle);
        erg->semantik.semantik = semantik;
        erg->semantik.asb = asb;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_semantik_analyse_beendet(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SEM_t* semantik,
    SYN_asb_t* asb)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET, quelle);
        erg->semantik.semantik = semantik;
        erg->semantik.asb = asb;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_comptime_begonnen(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    SYN_asb_t* asb,
    struct SEM_t* semantik)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_COMPTIME_BEGONNEN, quelle);
        erg->comptime.asb = asb;
        erg->comptime.semantik = semantik;
        erg->comptime.erfolgreich = false;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_comptime_beendet(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    SYN_asb_t* asb,
    struct SEM_t* semantik,
    w32 erfolgreich)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_COMPTIME_BEENDET, quelle);
        erg->comptime.asb = asb;
        erg->comptime.semantik = semantik;
        erg->comptime.erfolgreich = erfolgreich;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_ir_generierung_begonnen(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_IR_GENERIERUNG_BEGONNEN, quelle);
        erg->ir.modul = modul;
        erg->ir.pass_name = bis_text("");
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_ir_generierung_beendet(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_IR_GENERIERUNG_BEENDET, quelle);
        erg->ir.modul = modul;
        erg->ir.pass_name = bis_text("");
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_ir_optimierung_begonnen(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul,
    BIS_text_t pass_name)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEGONNEN, quelle);
        erg->ir.modul = modul;
        erg->ir.pass_name = pass_name;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_ir_optimierung_beendet(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SPF_ir_modul_t* modul,
    BIS_text_t pass_name)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEENDET, quelle);
        erg->ir.modul = modul;
        erg->ir.pass_name = pass_name;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_ausführung_begonnen(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    BIS_text_t routine_name)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_AUSFÜHRUNG_BEGONNEN, quelle);
        erg->ausführung.routine_name = routine_name;
        erg->ausführung.erfolgreich = false;
        erg->ausführung.rückgabe_ganz = 0;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_ausführung_beendet(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    BIS_text_t routine_name,
    w32 erfolgreich,
    g64 rückgabe_ganz)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_AUSFÜHRUNG_BEENDET, quelle);
        erg->ausführung.routine_name = routine_name;
        erg->ausführung.erfolgreich = erfolgreich;
        erg->ausführung.rückgabe_ganz = rückgabe_ganz;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_diagnose_gemeldet(
    BIS_speicher_t* speicher,
    BIS_text_t quelle,
    struct SPF_meldung_t* meldung)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_DIAGNOSE_GEMELDET, quelle);
        erg->diagnose.meldung = meldung;
    }
    return erg;
}

SPF_ereignis_t*
spf_ereignis_quelltext_eingespeist(
    BIS_speicher_t* speicher,
    BIS_text_t virtueller_name,
    BIS_text_t quelltext,
    g32 runde)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    if (erg != NULL)
    {
        spf_ereignis_init(erg, SPF_EREIGNIS_ART_QUELLTEXT_EINGESPEIST, virtueller_name);
        erg->quelltext_eingespeist.virtueller_name = virtueller_name;
        erg->quelltext_eingespeist.quelltext = quelltext;
        erg->quelltext_eingespeist.runde = runde;
    }
    return erg;
}

void
spf_ereignis_puffer_init(SPF_ereignis_puffer_t* puffer)
{
    if (puffer == NULL)
    {
        return;
    }

    bis_sf_init(&puffer->ereignisse);
}

void
spf_ereignis_puffer_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ereignis_puffer_t* puffer,
    SPF_ereignis_t ereignis)
{
    if (speicher == NULL || puffer == NULL)
    {
        return;
    }

    bis_sf_hinzufügen(speicher, &puffer->ereignisse, ereignis);
}

void
spf_ereignis_puffer_leeren(SPF_ereignis_puffer_t* puffer)
{
    if (puffer == NULL)
    {
        return;
    }

    bis_sf_leeren(&puffer->ereignisse);
}
