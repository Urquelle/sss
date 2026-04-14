#ifndef SPF_EREIGNIS_H
#define SPF_EREIGNIS_H

#include <time.h>
#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/glied.h"
#include "spf/asb.h"

typedef struct SPF_ereignis_t SPF_ereignis_t;
typedef struct SPF_ereignis_empfänger_t SPF_ereignis_empfänger_t;
typedef struct SPF_ereignis_empfänger_liste_t SPF_ereignis_empfänger_liste_t;

#define SPF_EREIGNIS_VERARBEITEN_FN(Name) void (Name)(BIS_speicher_t* speicher, SPF_ereignis_t* ereignis)
typedef SPF_EREIGNIS_VERARBEITEN_FN(SPF_EreignisVerarbeitenFn);

enum
{
    SPF_EREIGNIS_ART_UNBEKANNT                = 0,
    SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN     = 1,
    SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET      = 2,
    SPF_EREIGNIS_ART_GLIED_ERSTELLT           = 3,
    SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN  = 4,
    SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET   = 5,
    SPF_EREIGNIS_ART_SYNTAX_KNOTEN_ERSTELLT   = 6,
};
struct SPF_ereignis_t
{
    n32 art;
    BIS_text_t quelle;
    time_t erstellt_am;

    union
    {
        struct
        {
            SPF_glied_t* glied;
        } glied_erstellt;

        struct
        {
            SPF_syn_knoten_t* knoten;
        } syntax_knoten_erstellt;
    };
};

struct SPF_ereignis_empfänger_t
{
    BIS_text_t name;
    SPF_EreignisVerarbeitenFn* EreignisVerarbeiten;
};

SPF_ereignis_t* spf_ereignis_erstellen(BIS_speicher_t* speicher);
void spf_ereignis_init(SPF_ereignis_t* ereignis, n32 art, BIS_text_t quelle);

SPF_ereignis_t* spf_ereignis_lex_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_lex_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_syntax_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_syntax_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_glied_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SPF_glied_t* glied);
SPF_ereignis_t* spf_ereignis_syntax_knoten_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SPF_syn_knoten_t* knoten);

#endif
