#include "spf/ereignis.h"

SPF_ereignis_t*
spf_ereignis_erstellen(BIS_speicher_t* speicher)
{
    SPF_ereignis_t* erg = speicher->Anfordern(speicher, sizeof(SPF_ereignis_t));

    erg->art = SPF_EREIGNIS_ART_UNBEKANNT;
    time(&erg->erstellt_am);
    erg->quelle = bis_text("");

    return erg;
}

void
spf_ereignis_init(SPF_ereignis_t* ereignis, n32 art, BIS_text_t quelle)
{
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
spf_ereignis_syntax_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN, quelle);
    return erg;
}

SPF_ereignis_t*
spf_ereignis_syntax_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET, quelle);
    return erg;
}

SPF_ereignis_t*
spf_ereignis_glied_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SPF_glied_t* glied)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_GLIED_ERSTELLT, quelle);
    erg->glied_erstellt.glied = glied;
    return erg;
}

SPF_ereignis_t*
spf_ereignis_syntax_knoten_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SPF_syn_knoten_t* knoten)
{
    SPF_ereignis_t* erg = spf_ereignis_erstellen(speicher);
    spf_ereignis_init(erg, SPF_EREIGNIS_ART_SYNTAX_KNOTEN_ERSTELLT, quelle);
    erg->syntax_knoten_erstellt.knoten = knoten;
    return erg;
}