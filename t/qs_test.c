#include "bis/speicher.c"
#include "bis/text.c"
#include "bis/feld.c"
#include "bis/kette.c"
#include "bis/wert.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/bs.c"

#include "speicher_prüfungen.c"

#include <windows.h>

int main()
{
    SetConsoleOutputCP(CP_UTF8);

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    fprintf(stdout, "\n--- Speicher Prüfungen ---\n");
    Speicher_Prüfer sp_prüfer = speicher_prüfer();
    speicher_prüfer_alle_prüfungen_ausführen(&speicher, &sp_prüfer, stdout);

    return 0;
}
