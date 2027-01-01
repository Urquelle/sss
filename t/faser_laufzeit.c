// Die Laufzeit für t/stdlib/faser_unterbrechen.sss und die Zufallsprogramme in t/atomar_prüfungen.c: Sie unterbricht jede
// Faser, die länger als 0,1 ms rechnet, auch wenn niemand wartet
#define SSS_FASER_ANTEIL 100000LL
#define SSS_FASER_IMMER  1
#include "../q/rt/sss_rt.c"

long long
qs_unterbrechungen(void)
{
    return (long long)__atomic_load_n(&sss_unterbrechungen, __ATOMIC_RELAXED);
}
