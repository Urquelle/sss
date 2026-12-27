#ifndef __SPF_IR_STRENG_H__
#define __SPF_IR_STRENG_H__

#include "spf/ir.h"

// Der erste Mangel. `block` oder `index` -1: die Routine bzw. der Block als Ganzes
typedef struct SPF_ir_mangel_t
{
    g64 routine;
    g64 block;
    g64 index;
    char was[160]; // Satzteil nach »Befehl 3«, etwa »braucht ein Ziel«
} SPF_ir_mangel_t;

// Hält das ganze Modul, worauf sich Optimierung und Backends verlassen? Ob es richtig rechnet, sagt das nicht
w32 spf_ir_streng_prüfen(SPF_ir_modul_t* modul, SPF_ir_mangel_t* mangel);

#endif
