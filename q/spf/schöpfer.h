#ifndef __SSS_SCHÖPFER_H__
#define __SSS_SCHÖPFER_H__

#include "bis/speicher.h"
#include "bis/bs.h"
#include "bis/kette.h"
#include "bis/intern.h"
#include "spf/ereignis.h"
#include "spf/modul.h"

typedef struct SPF_schöpfer_t SPF_schöpfer_t;

struct SPF_schöpfer_t
{
    BIS_speicher_t* pspeicher; // INFO: permanent
    BIS_speicher_t* fspeicher; // INFO: flüchtig
    BIS_betriebssystem_t bs;
    BIS_kette_t empfänger;
    BIS_intern_t* intern;
    SPF_modul_speicher_t* module;
    g64 nächste_glied_id;
    g64 nächste_knoten_id;
};

SPF_schöpfer_t spf_schöpfer(BIS_speicher_t* pspeicher, BIS_speicher_t* fspeicher, BIS_betriebssystem_t bs);

n32 spf_ereignis_empfänger_abo(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_empfänger_t* empfänger);
w32 spf_ereignis_empfänger_abmelden(SPF_schöpfer_t* schöpfer, n32 id);
void spf_schöpfer_alle_benachrichtigen(SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis);

void spf_schöpfer_lexen_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
void spf_schöpfer_lexen_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
void spf_schöpfer_syntax_analyse_begonnen(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
void spf_schöpfer_syntax_analyse_beendet(SPF_schöpfer_t* schöpfer, BIS_text_t quelle);
void spf_schöpfer_glied_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SPF_glied_t* glied);
void spf_schöpfer_syntax_knoten_erstellt(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, SYN_knoten_t* knoten);

#endif

