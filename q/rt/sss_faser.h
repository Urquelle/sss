// Fasern (k/fibers.md): leichte Fäden auf wenigen Arbeiterfäden, dazu Warten und Wecken an einer Adresse für Fäden und
// Fasern. Eingebunden von sss_rt.c hinter dem Abschnitt »Fäden« und von q/spf/vm_faser.c, das vorher SSS_FASER_VM
// festlegt und selbst bereitstellt, was hier aus sss_rt.c kommt: `sss_rt_zustand_t` samt Lesen und Setzen,
// `sss_faden_panik` und SSS_FASER_AUSFÜHREN.
//
// Wer eine Faser anhält, legt sie nirgends ab, solange sie noch auf ihrem Stapel läuft: Sie wechselt erst zu ihrem
// Arbeiterfaden, und der führt auf seinem eigenen Stapel aus, was in `grund` steht. Vorher könnte ein anderer
// Arbeiterfaden sie schon weiterlaufen lassen.
//
// Hat kein Arbeiterfaden mehr etwas zu tun, wartet einer von ihnen als Wächter: bis zur nächsten Frist und, sobald das Programm
// einen Sockel angemeldet hat, am Anschluss des Betriebssystems für Netzereignisse (»Netzabfrage« unten).
//
// Plätze und Fäden sind zweierlei: Es gibt so viele Arbeitsplätze wie erlaubte Prozessorkerne, und nur ein Arbeiterfaden mit Platz
// führt Fasern aus. Steckt er zu lange in C, nimmt ihm der Überwacher den Platz und gibt ihn einem Ersatzfaden (»Überwacher«
// unten). Kehrt der Aufruf zurück, stellt sich die Faser wieder an.
//
// Reihenfolge der Sperren: Eimer -> Fristen. Alle übrigen werden einzeln gehalten.
#ifndef SSS_FASER_H
#define SSS_FASER_H

// sss_rt_faser_dienst; dieselben Nummern stehen in d/std/netz_system.sss. Wo nicht anders gesagt, ist das Argument ein
// sss_netzpunkt_t
enum
{
    SSS_FASER_DIENST_IN_FASER,       // ohne Argument: 1, wenn der Aufrufer in einer Faser läuft
    SSS_FASER_DIENST_PUNKT_NEHMEN,   // ohne Argument: ein neuer Punkt, 0: geht nicht
    SSS_FASER_DIENST_PUNKT_ABGEBEN,
    // Ab jetzt meldet das Betriebssystem, was sich am Sockel tut: unter Linux dem `sockel` des Punkts, unter Windows ist das
    // Argument selbst ein Sockel, denn dort gehört der Punkt zum einzelnen Aufruf. 0, der Fehler oder -1: geht nicht
    SSS_FASER_DIENST_ANMELDEN,
    SSS_FASER_DIENST_ABMELDEN,       // nur Linux: vor dem Schließen von `sockel`
    SSS_FASER_DIENST_EREIGNIS,       // nur Windows: das Ereignis des Punkts, 0: geht nicht
    SSS_FASER_DIENST_BEOBACHTEN,     // nur Windows: Wird es gesetzt, zählt `lesen` einmal weiter; gilt für ein Mal
    // Ohne Argument: Dazwischen bleibt die Faser auf ihrem Arbeiterfaden und darf nicht warten
    SSS_FASER_DIENST_ZUSAMMENHALTEN,
    SSS_FASER_DIENST_LOSLASSEN,
};

#if defined(__wasm__)

// Dort gibt es nur einen Faden, und niemand könnte ihn wecken
int64_t
sss_rt_faser_starten(void* routine, void* daten, uint64_t stapel_größe, const void* umgebung)
{
    (void)routine; (void)daten; (void)stapel_größe; (void)umgebung;
    return 0;
}

void sss_rt_faser_nachgeben(void) { }

int64_t
sss_rt_adresse_warten(const int64_t* adresse, int64_t erwartet, int64_t nanos)
{
    if (*adresse == erwartet && nanos < 0) sss_faden_panik("Warten ohne einen anderen Faden, der wecken könnte");
    return *adresse != erwartet;
}

void sss_rt_adresse_wecken(const int64_t* adresse, int64_t anzahl) { (void)adresse; (void)anzahl; }
int64_t sss_rt_faser_dienst(int64_t welcher, int64_t argument) { (void)welcher; (void)argument; return 0; }
void sss_rt_fremd_anfang(void) { }
void sss_rt_fremd_ende(void) { }
void sss_rt_callback_verlassen(void) { }
void sss_rt_faser_code(const void* anfang, const void* ende) { (void)anfang; (void)ende; }
void sss_rt_faser_unterbrechen(void) { }
static void sss_faser_am_faden(int dazu) { (void)dazu; }
static void sss_faser_nicht_in_c(void) { }
#if !defined(SSS_RT_BIBLIOTHEK)
static int64_t sss_faser_lebende(void) { return 0; }
#endif
int32_t sss_rt_faser_bitte = 0;

#else

#include <errno.h>
#if defined(_WIN32) || defined(WIN32)
typedef SRWLOCK sss_faser_sperre_t;
typedef CONDITION_VARIABLE sss_faser_bedingung_t;
#define SSS_FASER_SPERREN(s)    AcquireSRWLockExclusive(s)
#define SSS_FASER_ENTSPERREN(s) ReleaseSRWLockExclusive(s)
#else
#include <signal.h>
#if defined(__linux__)
#include <sys/epoll.h>
#include <sys/eventfd.h>
#endif
#include <sys/mman.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>
typedef pthread_mutex_t sss_faser_sperre_t;
typedef pthread_cond_t sss_faser_bedingung_t;
#define SSS_FASER_SPERREN(s)    pthread_mutex_lock(s)
#define SSS_FASER_ENTSPERREN(s) pthread_mutex_unlock(s)
#endif

#if defined(__has_feature)
#if __has_feature(address_sanitizer)
#define SSS_FASER_ASAN 1
void __asan_unpoison_memory_region(const volatile void* anfang, size_t größe);
void __sanitizer_start_switch_fiber(void** ablage, const void* unten, size_t größe);
void __sanitizer_finish_switch_fiber(void* ablage, const void** unten, size_t* größe);
#endif
#endif

#define SSS_FASER_EIMER        4096 // Zweierpotenz
#define SSS_FASER_EIMER_BITS   12
#define SSS_FASER_STEHLEN      64   // so viele Fasern nimmt ein Arbeiterfaden einem anderen höchstens auf einmal
#define SSS_FASER_GEMEINSAM    61   // nach so vielen Fasern sieht ein Arbeiterfaden zuerst in die gemeinsame Schlange
#if !defined(SSS_FASER_VORRAT)
#define SSS_FASER_VORRAT       1024 // so viele beendete Fasern behalten ihren Stapel für die nächsten
#endif
#define SSS_FASER_SYSTEM_MIN   (256ULL * 1024ULL)
#define SSS_FASER_ARBEITER_MIN (256ULL * 1024ULL) // Stapel eines Arbeiterfadens: Dort läuft nur der Zeitplaner
#define SSS_FASER_SCHUTZ       (64ULL * 1024ULL)  // größer als jeder Rahmen, der unter Linux ohne Abtasten entsteht
#define SSS_FASER_ZUSAGE       (64ULL * 1024ULL)  // Schritt, in dem die Arena unter Windows wächst
#define SSS_FASER_ÜBERLAUF     (16UL * 1024UL)    // Rest des Stapels, auf dem Windows einen Überlauf meldet
#define SSS_FASER_NIE          INT64_MAX
#define SSS_ARBEITER_HÖCHSTENS 10000 // mit allen, die in C stecken; danach warten die übrigen Fasern
#define SSS_ERSATZ_VORRAT      64    // so viele Arbeiterfäden ohne Platz warten auf den nächsten, weitere enden
#define SSS_ÜBERWACHER_KURZ    250000LL   // Abstand zweier Runden in ns, nachdem jemand seinen Platz verloren hat
#define SSS_ÜBERWACHER_LANG    10000000LL // verdoppelt sich bis hierhin
#define SSS_ÜBERWACHER_RUHE    100        // nach so vielen Runden mit einem schlafenden Arbeiterfaden schläft auch er
// Die beiden setzt auch t/faser_laufzeit.c, um zu prüfen
#if !defined(SSS_FASER_ANTEIL)
#define SSS_FASER_ANTEIL       10000000LL // so lange darf eine Faser rechnen, wenn andere warten, ns
#define SSS_FASER_IMMER        0          // 1: auch, wenn niemand wartet
#endif
#define SSS_NETZ_EREIGNISSE    64 // so viele nimmt ein Arbeiterfaden auf einmal
#define SSS_NETZ_BLOCK         64 // so viele Punkte werden auf einmal angelegt
#define SSS_NETZ_GEDULD        1000000000LL // so lange darf ein Abbruch am Ende eines VM-Laufs dauern, ns

// Auf einer anderen Plattform lässt sich keine Faser anlegen; Warten und Wecken an einer Adresse geht trotzdem
#if defined(_WIN32) || defined(WIN32) || (defined(__x86_64__) && defined(__ELF__))
#define SSS_FASER_WECHSEL 1
#else
#define SSS_FASER_WECHSEL 0
#endif

// Die VM wechselt selbst, wenn eine Faser zu lange rechnet (q/spf/vm_faser.c)
#if !defined(SSS_FASER_VM) && SSS_FASER_WECHSEL && defined(__x86_64__)
#define SSS_FASER_SIGNALE 1
#else
#define SSS_FASER_SIGNALE 0
#endif

#if !defined(SSS_FASER_VM)
#define SSS_FASER_AUSFÜHREN(f) sss_faden_schale((f)->routine, (f)->daten, (f)->umgebung)
#endif

typedef enum { SSS_FASER_PARKT = 1, SSS_FASER_GIBT_NACH, SSS_FASER_FERTIG } sss_faser_grund_e;

typedef struct sss_faser_t
{
    struct sss_faser_t* danach; // in genau einer Liste: bereit, geweckt oder Vorrat
    struct sss_arbeiter_t* arbeiter; // der sie gerade ausführt
    sss_faser_grund_e grund;
    int zusammengehalten; // > 0: bleibt auf ihrem Arbeiterfaden (SSS_FASER_DIENST_ZUSAMMENHALTEN)
    int am_faden; // > 0: bleibt dort, darf aber warten (sss_faser_am_faden)
    sss_faser_sperre_t* sperre; // PARKT: gibt der Arbeiterfaden nach dem Wechsel frei
#if !defined(SSS_FASER_VM)
    void* routine;
    void* daten;
    uint8_t* umgebung;
#endif
    sss_rt_zustand_t zustand; // was sss_rt.c oder die VM je Faden führt, solange die Faser nicht läuft
#if defined(_WIN32) || defined(WIN32)
    void* kontext; // Faser des Betriebssystems
#else
    void* kontext; // RSP
    uint8_t* bereich; // Schutzseiten, Stapel, Arena
    uint64_t bereich_größe;
#endif
#if defined(SSS_FASER_ASAN)
    void* asan_ablage;
    const void* stapel_unten; // unter Windows erst bekannt, wenn sie läuft
    size_t stapel_größe;
    const void* arbeiter_unten;
    size_t arbeiter_größe;
#endif
    uint8_t* arena;
    uint64_t arena_größe;
    uint64_t system_größe;
} sss_faser_t;

typedef struct
{
    sss_faser_t* erste;
    sss_faser_t* letzte;
    int64_t anzahl; // atomar lesbar, geändert nur unter der Sperre
} sss_faser_liste_t;

#if defined(SSS_FASER_VM)
// Was der Überwacher von einem Faden wissen muss. In nativen Programmen steht es in sss_rt.c, und der erzeugte Code schreibt
// selbst hinein
typedef struct
{
    int32_t in_c;    // führt gerade C aus
    int32_t ersetzt; // hat dabei vielleicht seinen Platz verloren; sieht nach jedem Aufruf nach
} sss_fremd_stand_t;
static _Thread_local sss_fremd_stand_t sss_rt_fremd_stand;
#endif

// Ein Arbeitsplatz. Ein Arbeiterfaden behält ihn auch, wenn er schläft
typedef struct sss_platz_t
{
    _Alignas(64) sss_faser_sperre_t sperre;
    sss_faser_liste_t bereit;
    // Atomar: ungerade, solange hier eine Faser läuft, und für jede ein neuer Wert. Der Überwacher nimmt den Platz weg, indem er
    // selbst weiterzählt
    _Alignas(64) uint64_t lauf;
    uint32_t runde;
    uint32_t zufall;
    int sucht; // zählt in sss_suchende
    // Nur der Überwacher, sobald alle angelegt sind
    struct sss_arbeiter_t* arbeiter;
    uint64_t gesehen; // `lauf`, als hier zuletzt C lief, sonst 0
    uint64_t rechnet; // `lauf`, der seit `seit` zu sehen ist
    int64_t seit;
    int gebeten;      // ihn schon zu unterbrechen versucht
    uint64_t bitte;   // atomar: diesen `lauf` soll sss_rt_faser_unterbrechen anhalten
    // Nur unter sss_schlaf_sperre
    sss_faser_bedingung_t weckruf;
    int geweckt;
    int am_netz;     // schläft nicht auf `weckruf`, sondern am Netzanschluss
    int angestoßen;  // dort liegt schon ein Zeichen für ihn
    struct sss_platz_t* nächster_schläfer;
} sss_platz_t;

typedef struct sss_arbeiter_t
{
    void* kontext;
    sss_faser_t* läuft;
    sss_platz_t* platz;       // NULL: keiner. Ist er verloren, steht er hier noch, bis die Faser anhält
    sss_fremd_stand_t* stand; // atomar: seiner, NULL: noch nicht so weit; `faden` gilt erst danach
    uint64_t unterbrochen_bei; // dort geht es weiter, sobald sss_faser_unterbrochen es abgeholt hat
#if defined(_WIN32) || defined(WIN32)
    HANDLE faden;
#else
    pthread_t faden;
#endif
    // Nur unter sss_ersatz_sperre
    sss_faser_bedingung_t weckruf;
    int neu; // wartet auf einen Platz, ohne in sss_ersatz zu stehen
    struct sss_arbeiter_t* danach; // in sss_ersatz
#if !defined(_WIN32) && !defined(WIN32)
    void* signalstapel;
#endif
#if defined(SSS_FASER_ASAN)
    void* asan_ablage;
#endif
} sss_arbeiter_t;

#define SSS_FASER_MELDUNG_WARTEN   "Eine Faser darf zwischen Zusammenhalten und Freigeben nicht warten"
#define SSS_FASER_MELDUNG_FREIGEBEN "Freigeben in einer Faser ohne Zusammenhalten"

// Ein Aufruf, der an einer Adresse wartet; liegt auf seinem Stapel
typedef struct sss_wartender_t
{
    const int64_t* adresse;
    struct sss_eimer_t* eimer;
    struct sss_wartender_t* davor;
    struct sss_wartender_t* danach;
    sss_faser_t* faser; // NULL: ein Faden, er schläft auf `weckruf`
    sss_faser_bedingung_t* weckruf;
    int fertig; // geweckt oder abgelaufen, nicht mehr in der Liste
    int abgelaufen;
    int64_t frist;
    int64_t frist_platz; // in sss_fristen, -1: keine
    const int32_t* abbruch; // NULL oder ein Zeichen, nach dem niemand mehr warten darf (sss_abbruch_wecken)
} sss_wartender_t;

typedef struct sss_eimer_t
{
    _Alignas(64) sss_faser_sperre_t sperre;
    sss_wartender_t* erster;
    sss_wartender_t* letzter;
    int64_t wartende; // atomar: Wer weckt, sieht hier ohne Sperre, dass niemand da ist
} sss_eimer_t;

static sss_eimer_t sss_eimer[SSS_FASER_EIMER]; // genullt sind die Sperren unter Windows und Linux frei

static sss_faser_sperre_t sss_anlegen_sperre;
static sss_platz_t* sss_plätze = NULL; // atomar; gesetzt, wenn alle angelegt sind
static int sss_plätze_anzahl = 0;
static _Thread_local sss_arbeiter_t* sss_arbeiter_eigener = NULL;

static sss_faser_sperre_t sss_gemeinsam_sperre;
static sss_faser_liste_t sss_gemeinsam;

static sss_faser_sperre_t sss_schlaf_sperre;
static sss_platz_t* sss_schläfer = NULL;
static sss_platz_t* sss_wächter = NULL; // schläft nur bis zur nächsten Frist oder bis zum nächsten Netzereignis
static int sss_wächter_am_netz = 0;        // atomar lesbar
static int64_t sss_schläfer_anzahl = 0; // atomar lesbar
static int64_t sss_suchende = 0;        // atomar: Arbeiterfäden, die geweckt wurden und noch nichts gefunden haben
static sss_faser_bedingung_t sss_überwacher_weckruf;
static int sss_überwacher_ruht = 0; // bis niemand mehr schläft
static int64_t sss_unterbrechungen = 0; // atomar, nur zum Prüfen

static sss_faser_sperre_t sss_ersatz_sperre;
static sss_arbeiter_t* sss_ersatz = NULL; // ohne Platz, warten auf einen
static int64_t sss_ersatz_anzahl = 0;
static int64_t sss_arbeiter_anzahl = 0; // mit und ohne Platz

static sss_faser_sperre_t sss_fristen_sperre;
static sss_wartender_t** sss_fristen = NULL; // Halde, die nächste Frist oben
static int64_t sss_fristen_anzahl = 0;
static int64_t sss_fristen_platz = 0;
static int64_t sss_nächste_frist = SSS_FASER_NIE; // atomar lesbar

static sss_faser_sperre_t sss_vorrat_sperre;
static sss_faser_t* sss_vorrat = NULL;
static int64_t sss_vorrat_anzahl = 0;
static int64_t sss_fasern_lebend = 0; // atomar

#if !defined(SSS_RT_BIBLIOTHEK) && !defined(SSS_FASER_VM) // sonst beendet nicht die Laufzeit das Programm
static int64_t
sss_faser_lebende(void)
{
    return __atomic_load_n(&sss_fasern_lebend, __ATOMIC_ACQUIRE);
}
#endif

// Uhr und Schlafen {{{

static int64_t
sss_faser_jetzt(void)
{
#if defined(_WIN32) || defined(WIN32)
    static int64_t takt = 0;
    int64_t t = __atomic_load_n(&takt, __ATOMIC_RELAXED);
    LARGE_INTEGER wert;
    if (t == 0)
    {
        QueryPerformanceFrequency(&wert);
        t = wert.QuadPart;
        __atomic_store_n(&takt, t, __ATOMIC_RELAXED);
    }
    QueryPerformanceCounter(&wert);
    return wert.QuadPart / t * 1000000000LL + wert.QuadPart % t * 1000000000LL / t;
#else
    struct timespec wert;
    clock_gettime(CLOCK_MONOTONIC, &wert);
    return (int64_t)wert.tv_sec * 1000000000LL + wert.tv_nsec;
#endif
}

static int64_t
sss_faser_frist(int64_t nanos)
{
    int64_t jetzt = sss_faser_jetzt();
    return nanos > SSS_FASER_NIE - 1 - jetzt ? SSS_FASER_NIE - 1 : jetzt + nanos;
}

static void
sss_bedingung_init(sss_faser_bedingung_t* b)
{
#if defined(_WIN32) || defined(WIN32)
    InitializeConditionVariable(b);
#else
    pthread_condattr_t merkmale;
    pthread_condattr_init(&merkmale);
    pthread_condattr_setclock(&merkmale, CLOCK_MONOTONIC);
    pthread_cond_init(b, &merkmale);
    pthread_condattr_destroy(&merkmale);
#endif
}

static void
sss_bedingung_wecken(sss_faser_bedingung_t* b)
{
#if defined(_WIN32) || defined(WIN32)
    WakeConditionVariable(b);
#else
    pthread_cond_signal(b);
#endif
}

// Höchstens bis `frist`; kann auch ohne Grund zurückkehren
static void
sss_bedingung_warten(sss_faser_bedingung_t* b, sss_faser_sperre_t* sperre, int64_t frist)
{
#if defined(_WIN32) || defined(WIN32)
    DWORD ms = INFINITE;
    if (frist != SSS_FASER_NIE)
    {
        // Aufrunden, sonst dreht sich die Schleife im letzten Bruchteil einer Millisekunde
        int64_t rest = frist - sss_faser_jetzt();
        rest = rest <= 0 ? 0 : (rest - 1) / 1000000 + 1;
        ms = rest >= (int64_t)INFINITE ? INFINITE - 1 : (DWORD)rest;
    }
    SleepConditionVariableSRW(b, sperre, ms, 0);
#else
    if (frist == SSS_FASER_NIE)
    {
        pthread_cond_wait(b, sperre);
        return;
    }
    struct timespec ende = { .tv_sec = (time_t)(frist / 1000000000LL), .tv_nsec = (long)(frist % 1000000000LL) };
    pthread_cond_timedwait(b, sperre, &ende);
#endif
}
// }}}

// Wechsel zwischen Stapeln {{{

// Die Adresse einer fadenlokalen Variable darf kein Aufruf über einen Wechsel hinweg behalten, denn danach läuft die Faser
// vielleicht auf einem anderen Faden. Deshalb nie einbetten.
__attribute__((noinline)) static sss_arbeiter_t*
sss_arbeiter_dieser(void)
{
    sss_arbeiter_t* a = sss_arbeiter_eigener;
    __asm__ volatile("" : "+r"(a) : : "memory");
    return a;
}

static sss_faser_t*
sss_faser_diese(void)
{
    sss_arbeiter_t* a = sss_arbeiter_dieser();
    return a != NULL ? a->läuft : NULL;
}

// Nie einbetten, aus demselben Grund
__attribute__((noinline)) static sss_fremd_stand_t*
sss_fremd_stand_dieser(void)
{
#if !defined(SSS_FASER_VM) && (defined(_WIN32) || defined(WIN32))
    sss_fremd_stand_t* erg = (sss_fremd_stand_t*)((uint8_t*)NtCurrentTeb() + sss_rt_fremd_versatz);
#else
    sss_fremd_stand_t* erg = &sss_rt_fremd_stand;
#endif
    __asm__ volatile("" : "+r"(erg) : : "memory");
    return erg;
}

#if !SSS_FASER_WECHSEL
static void sss_faser_stapel_wechseln(void** alt, void* neu) { (void)alt; (void)neu; }
#elif !defined(_WIN32) && !defined(WIN32)
// Sichert, was die Aufrufkonvention verlangt, legt RSP in `*alt` ab und macht auf dem Stapel `neu` weiter
void sss_faser_stapel_wechseln(void** alt, void* neu);
// Hier beginnt eine neue Faser: RBX trägt sie, R12 ihre Hauptroutine
void sss_faser_stapel_anfang(void);
__asm__(
    ".text\n"
    ".p2align 4\n"
    ".hidden sss_faser_stapel_wechseln\n"
    ".globl sss_faser_stapel_wechseln\n"
    ".type sss_faser_stapel_wechseln, @function\n"
    "sss_faser_stapel_wechseln:\n"
    "    pushq %rbp\n"
    "    pushq %rbx\n"
    "    pushq %r12\n"
    "    pushq %r13\n"
    "    pushq %r14\n"
    "    pushq %r15\n"
    "    subq $8, %rsp\n"
    "    stmxcsr (%rsp)\n"
    "    fnstcw 4(%rsp)\n"
    "    movq %rsp, (%rdi)\n"
    "    movq %rsi, %rsp\n"
    "    ldmxcsr (%rsp)\n"
    "    fldcw 4(%rsp)\n"
    "    addq $8, %rsp\n"
    "    popq %r15\n"
    "    popq %r14\n"
    "    popq %r13\n"
    "    popq %r12\n"
    "    popq %rbx\n"
    "    popq %rbp\n"
    "    ret\n"
    ".size sss_faser_stapel_wechseln, .-sss_faser_stapel_wechseln\n"
    ".p2align 4\n"
    ".hidden sss_faser_stapel_anfang\n"
    ".globl sss_faser_stapel_anfang\n"
    ".type sss_faser_stapel_anfang, @function\n"
    "sss_faser_stapel_anfang:\n"
    "    movq %rbx, %rdi\n"
    "    xorl %ebp, %ebp\n"
    "    callq *%r12\n"
    "    ud2\n"
    ".size sss_faser_stapel_anfang, .-sss_faser_stapel_anfang\n");
#endif

// Der letzte Fehler gehört der Faser, das Betriebssystem führt ihn aber je Faden. Nie einbetten, aus demselben Grund wie oben
__attribute__((noinline)) static void
sss_fehlerstand_lesen(int stand[2])
{
    stand[0] = errno;
#if defined(_WIN32) || defined(WIN32)
    stand[1] = (int)GetLastError();
#endif
}

__attribute__((noinline)) static void
sss_fehlerstand_setzen(const int stand[2])
{
    errno = stand[0];
#if defined(_WIN32) || defined(WIN32)
    SetLastError((DWORD)stand[1]);
#endif
}

// Hält die laufende Faser an; ihr Arbeiterfaden erledigt, was in `grund` steht
static void
sss_faser_anhalten(sss_faser_t* f, sss_faser_grund_e grund)
{
    int fehlerstand[2] = {0};
    sss_fehlerstand_lesen(fehlerstand);
    f->grund = grund;
#if defined(SSS_FASER_ASAN)
    __sanitizer_start_switch_fiber(&f->asan_ablage, f->arbeiter_unten, f->arbeiter_größe);
#endif
#if defined(_WIN32) || defined(WIN32)
    SwitchToFiber(f->arbeiter->kontext);
#else
    sss_faser_stapel_wechseln(&f->kontext, f->arbeiter->kontext);
#endif
#if defined(SSS_FASER_ASAN)
    __sanitizer_finish_switch_fiber(f->asan_ablage, &f->arbeiter_unten, &f->arbeiter_größe);
#endif
    sss_fehlerstand_setzen(fehlerstand);
}

#if !defined(SSS_FASER_VM)
// Nach einem Aufruf in C, wenn `ersetzt` steht: Den Platz hat jetzt vielleicht ein anderer, also stellt sich die Faser an
__attribute__((used)) void
sss_faser_aus_c(void)
{
    sss_faser_t* f = sss_faser_diese();
    if (f != NULL && f->zusammengehalten == 0 && f->am_faden == 0) sss_faser_anhalten(f, SSS_FASER_GIBT_NACH);
}

static void
sss_faser_am_faden(int dazu)
{
    sss_faser_t* f = sss_faser_diese();
    if (f != NULL) f->am_faden += dazu;
}

static void
sss_faser_nicht_in_c(void)
{
    __atomic_store_n(&sss_fremd_stand_dieser()->in_c, 0, __ATOMIC_RELAXED);
}

#if defined(__x86_64__)
// Dasselbe für erzeugten Code: Was C geliefert hat (RAX, RDX, XMM0, XMM1), bleibt erhalten
__asm__(
    ".text\n"
    ".p2align 4\n"
    ".globl sss_rt_fremd_ersetzt\n"
#if defined(_WIN32) || defined(WIN32)
    ".def sss_rt_fremd_ersetzt; .scl 2; .type 32; .endef\n"
    ".seh_proc sss_rt_fremd_ersetzt\n"
#else
    ".hidden sss_rt_fremd_ersetzt\n"
    ".type sss_rt_fremd_ersetzt, @function\n"
#endif
    "sss_rt_fremd_ersetzt:\n"
    "    subq $88, %rsp\n"
#if defined(_WIN32) || defined(WIN32)
    "    .seh_stackalloc 88\n"
    "    .seh_endprologue\n"
#endif
    "    movq %rax, 32(%rsp)\n"
    "    movq %rdx, 40(%rsp)\n"
    "    movups %xmm0, 48(%rsp)\n"
    "    movups %xmm1, 64(%rsp)\n"
#if defined(_WIN32) || defined(WIN32)
    "    callq sss_faser_aus_c\n"
#else
    "    callq sss_faser_aus_c@PLT\n"
#endif
    "    movq 32(%rsp), %rax\n"
    "    movq 40(%rsp), %rdx\n"
    "    movups 48(%rsp), %xmm0\n"
    "    movups 64(%rsp), %xmm1\n"
    "    addq $88, %rsp\n"
    "    retq\n"
#if defined(_WIN32) || defined(WIN32)
    "    .seh_endproc\n"
#else
    ".size sss_rt_fremd_ersetzt, .-sss_rt_fremd_ersetzt\n"
#endif
);
#endif
#endif

// Nach dem Ende ihrer Routine wartet die Faser mit ihrem Stapel im Vorrat auf die nächste
static void
sss_faser_hauptteil(sss_faser_t* f)
{
#if defined(SSS_FASER_ASAN)
    __sanitizer_finish_switch_fiber(NULL, &f->arbeiter_unten, &f->arbeiter_größe);
#if defined(_WIN32) || defined(WIN32)
    ULONG_PTR unten = 0;
    ULONG_PTR oben = 0;
    GetCurrentThreadStackLimits(&unten, &oben);
    f->stapel_unten = (const void*)unten;
    f->stapel_größe = (size_t)(oben - unten);
    // Der Arbeiterfaden kannte die Grenzen noch nicht: als Wechsel auf denselben Stapel nachtragen
    void* ablage = NULL;
    __sanitizer_start_switch_fiber(&ablage, f->stapel_unten, f->stapel_größe);
    __sanitizer_finish_switch_fiber(ablage, NULL, NULL);
#endif
#endif
#if defined(_WIN32) || defined(WIN32)
    ULONG rest = SSS_FASER_ÜBERLAUF;
    SetThreadStackGuarantee(&rest); // gehört zum Stapel, wandert also mit der Faser
#endif
    for (;;)
    {
        SSS_FASER_AUSFÜHREN(f);
        sss_faser_anhalten(f, SSS_FASER_FERTIG);
    }
}

#if defined(_WIN32) || defined(WIN32)
static void WINAPI
sss_faser_einstieg(void* faser)
{
    sss_faser_hauptteil((sss_faser_t*)faser);
}
#endif
// }}}

// Anlegen und Freigeben {{{

static void
sss_faser_freigeben(sss_faser_t* f)
{
    if (f == NULL) return;
#if defined(SSS_FASER_ASAN)
    // Sie steht mitten in einer Funktion. Was ASan um deren Variablen gesperrt hat, träfe den nächsten Stapel an dieser Stelle
    if (f->stapel_unten != NULL) __asan_unpoison_memory_region(f->stapel_unten, f->stapel_größe);
#endif
#if defined(_WIN32) || defined(WIN32)
    if (f->kontext != NULL) DeleteFiber(f->kontext);
    if (f->arena != NULL) VirtualFree(f->arena, 0, MEM_RELEASE);
#else
    if (f->bereich != NULL) munmap(f->bereich, (size_t)f->bereich_größe);
#endif
#if !defined(SSS_FASER_VM)
    free(f->umgebung);
#endif
    free(f);
}

// Mit Stapel und Arena, beides nur reserviert; NULL, wenn das Betriebssystem nichts mehr hergibt
#if !SSS_FASER_WECHSEL
static sss_faser_t*
sss_faser_anlegen(uint64_t arena_größe, uint64_t system_größe)
{
    (void)arena_größe; (void)system_größe; (void)sss_faser_hauptteil;
    return NULL;
}
#else
static sss_faser_t*
sss_faser_anlegen(uint64_t arena_größe, uint64_t system_größe)
{
    sss_faser_t* f = (sss_faser_t*)calloc(1, sizeof(sss_faser_t));
    if (f == NULL) return NULL;
    f->arena_größe = arena_größe;
    f->system_größe = system_größe;
#if defined(SSS_FASER_VM)
    int gut = 1;
#else
    f->umgebung = (uint8_t*)calloc(1, (size_t)sss_umgebung_größe);
    int gut = f->umgebung != NULL;
#endif
#if defined(_WIN32) || defined(WIN32)
    if (gut)
    {
        f->arena = (uint8_t*)VirtualAlloc(NULL, (SIZE_T)arena_größe, MEM_RESERVE, PAGE_READWRITE);
        f->kontext = CreateFiberEx(4096, (SIZE_T)system_größe, FIBER_FLAG_FLOAT_SWITCH, sss_faser_einstieg, f);
        gut = f->arena != NULL && f->kontext != NULL;
    }
#else
    if (gut)
    {
        // Der Stapel wächst nach unten, die Arena ab derselben Stelle nach oben. So liegen die benutzten Seiten beisammen und
        // brauchen zusammen nur eine Seitentafel.
        f->bereich_größe = SSS_FASER_SCHUTZ + system_größe + arena_größe;
        void* b = mmap(NULL, (size_t)f->bereich_größe, PROT_READ | PROT_WRITE,
            MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE | MAP_STACK, -1, 0);
        f->bereich = b != MAP_FAILED ? (uint8_t*)b : NULL;
        gut = f->bereich != NULL && mprotect(f->bereich, SSS_FASER_SCHUTZ, PROT_NONE) == 0;
    }
    if (gut)
    {
#if defined(MADV_NOHUGEPAGE)
        // Eine große Seite belegte sofort 2 MiB je Faser; kennt der Kern keine, scheitert das ohne Schaden
        (void)madvise(f->bereich + SSS_FASER_SCHUTZ, (size_t)(system_größe + arena_größe), MADV_NOHUGEPAGE);
#endif
        f->arena = f->bereich + SSS_FASER_SCHUTZ + system_größe;
#if defined(SSS_FASER_ASAN)
        f->stapel_unten = f->bereich + SSS_FASER_SCHUTZ;
        f->stapel_größe = (size_t)system_größe;
#endif
        uint64_t* oben = (uint64_t*)(void*)f->arena;
        // Am Eintritt in sss_faser_stapel_anfang muss RSP durch 16 teilbar sein
        *--oben = 0;
        *--oben = 0;
        *--oben = (uint64_t)(uintptr_t)sss_faser_stapel_anfang;
        *--oben = 0; // RBP
        *--oben = (uint64_t)(uintptr_t)f; // RBX
        *--oben = (uint64_t)(uintptr_t)sss_faser_hauptteil; // R12
        *--oben = 0;
        *--oben = 0;
        *--oben = 0;
        *--oben = 0x0000037F00001F80ULL; // x87-Steuerwort und MXCSR wie beim Start eines Fadens
        f->kontext = oben;
    }
#endif
    if (!gut)
    {
        sss_faser_freigeben(f);
        return NULL;
    }
    return f;
}
#endif

static sss_faser_t*
sss_faser_holen(uint64_t arena_größe, uint64_t system_größe)
{
    SSS_FASER_SPERREN(&sss_vorrat_sperre);
    sss_faser_t* f = sss_vorrat;
    if (f != NULL && f->arena_größe == arena_größe && f->system_größe == system_größe)
    {
        sss_vorrat = f->danach;
        sss_vorrat_anzahl -= 1;
    }
    else
    {
        f = NULL;
    }
    SSS_FASER_ENTSPERREN(&sss_vorrat_sperre);
    return f != NULL ? f : sss_faser_anlegen(arena_größe, system_größe);
}

static void
sss_faser_zurücklegen(sss_faser_t* f)
{
    SSS_FASER_SPERREN(&sss_vorrat_sperre);
    int behalten = sss_vorrat_anzahl < SSS_FASER_VORRAT;
    if (behalten)
    {
        f->danach = sss_vorrat;
        sss_vorrat = f;
        sss_vorrat_anzahl += 1;
    }
    SSS_FASER_ENTSPERREN(&sss_vorrat_sperre);
    if (!behalten) sss_faser_freigeben(f);
}
// }}}

// Netzabfrage: der Anschluss {{{
// Unter Linux ein epoll, unter Windows ein Vervollständigungsport. Jede Meldung zählt ein Wort in einem `sss_netzpunkt_t`
// weiter und weckt, wer an dessen Adresse wartet. Wer warten will, merkt sich erst den Stand des Worts, versucht dann seinen
// Aufruf und wartet, solange der Stand noch gilt. Ein Zählen zu viel schadet also nie, und deshalb darf eine Meldung auch dann
// noch eintreffen, wenn der Punkt schon jemand anderem gehört: Punkte werden nie freigegeben.

typedef struct sss_netzpunkt_t
{
    // Bis `überlappt` so wie NetzBsPunkt in d/std/netz_system.sss
    int64_t lesen;     // unter Windows für alles
    int64_t schreiben;
    uint64_t sockel;
    uint64_t vorgang;  // wohin das Betriebssystem gerade schreibt, sonst 0; danach sucht sss_netz_abbrechen
#if defined(_WIN32) || defined(WIN32)
    OVERLAPPED überlappt;
    HANDLE ereignis;
    PTP_WAIT beobachter;
#endif
    struct sss_netzpunkt_t* danach; // im Vorrat
} sss_netzpunkt_t;

typedef struct sss_netzblock_t
{
    struct sss_netzblock_t* danach;
    sss_netzpunkt_t punkte[SSS_NETZ_BLOCK];
} sss_netzblock_t;

static sss_faser_sperre_t sss_netz_sperre;
static sss_netzblock_t* sss_netzblöcke = NULL;
static sss_netzpunkt_t* sss_netz_vorrat = NULL;
static int sss_netz_an = 0; // atomar; danach ändert sich der Anschluss nicht mehr

#if defined(_WIN32) || defined(WIN32)
#define SSS_NETZ 1
typedef OVERLAPPED_ENTRY sss_netzereignis_t;
static HANDLE sss_netz_anschluss = NULL;
#elif defined(__linux__)
#define SSS_NETZ 1
typedef struct epoll_event sss_netzereignis_t;
static int sss_netz_anschluss = -1;
static int sss_netz_zeichen = -1; // eventfd am Anschluss
#else
#define SSS_NETZ 0
typedef struct { int keins; } sss_netzereignis_t;
#endif

static int
sss_netz_bereit(void)
{
    return __atomic_load_n(&sss_netz_an, __ATOMIC_SEQ_CST);
}

static int
sss_netz_anschluss_anlegen(void)
{
#if defined(_WIN32) || defined(WIN32)
    sss_netz_anschluss = CreateIoCompletionPort(INVALID_HANDLE_VALUE, NULL, 0, (DWORD)INT32_MAX);
    return sss_netz_anschluss != NULL;
#elif SSS_NETZ
    if (sss_netz_anschluss < 0) sss_netz_anschluss = epoll_create1(EPOLL_CLOEXEC);
    if (sss_netz_zeichen < 0) sss_netz_zeichen = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    struct epoll_event e = { .events = EPOLLIN | EPOLLET, .data.ptr = NULL };
    return sss_netz_anschluss >= 0 && sss_netz_zeichen >= 0 &&
        epoll_ctl(sss_netz_anschluss, EPOLL_CTL_ADD, sss_netz_zeichen, &e) == 0;
#else
    return 0;
#endif
}

// Legt ein Zeichen an den Anschluss: Wer dort schläft, kehrt zurück
static void
sss_netz_anstoßen(void)
{
#if defined(_WIN32) || defined(WIN32)
    PostQueuedCompletionStatus(sss_netz_anschluss, 0, 0, NULL);
#elif SSS_NETZ
    // Jedes Schreiben meldet sich neu (EPOLLET), gelesen wird das Zeichen deshalb nie
    uint64_t eins = 1;
    ssize_t egal = write(sss_netz_zeichen, &eins, sizeof(eins));
    (void)egal;
#endif
}

// Holt Meldungen ab und wartet darauf höchstens bis `frist`, mit 0 gar nicht. `zeichen`: Eines von sss_netz_anstoßen war dabei;
// gezählt wird es nicht
static int
sss_netz_holen(sss_netzereignis_t* ereignisse, int64_t frist, int* zeichen)
{
    *zeichen = 0;
#if SSS_NETZ
    int64_t ms = -1;
    if (frist == 0)
    {
        ms = 0;
    }
    else if (frist != SSS_FASER_NIE)
    {
        int64_t rest = frist - sss_faser_jetzt();
        ms = rest <= 0 ? 0 : (rest - 1) / 1000000 + 1;
        ms = ms > INT32_MAX ? INT32_MAX : ms;
    }
    int gültig = 0;
#if defined(_WIN32) || defined(WIN32)
    ULONG anzahl = 0;
    if (!GetQueuedCompletionStatusEx(
            sss_netz_anschluss, ereignisse, SSS_NETZ_EREIGNISSE, &anzahl, ms < 0 ? INFINITE : (DWORD)ms, FALSE))
    {
        return 0;
    }
    for (ULONG i = 0; i < anzahl; ++i)
    {
        if (ereignisse[i].lpOverlapped == NULL) *zeichen = 1; else ereignisse[gültig++] = ereignisse[i];
    }
#else
    int anzahl = epoll_wait(sss_netz_anschluss, ereignisse, SSS_NETZ_EREIGNISSE, (int)ms);
    for (int i = 0; i < anzahl; ++i)
    {
        if (ereignisse[i].data.ptr == NULL) *zeichen = 1; else ereignisse[gültig++] = ereignisse[i];
    }
#endif
    return gültig;
#else
    (void)ereignisse; (void)frist;
    return 0;
#endif
}
// }}}

// Bereite Fasern {{{

// Nur unter sss_schlaf_sperre
static void
sss_arbeiter_anstoßen(sss_platz_t* a)
{
    if (!a->am_netz)
    {
        sss_bedingung_wecken(&a->weckruf);
    }
    else if (!a->angestoßen)
    {
        a->angestoßen = 1;
        sss_netz_anstoßen();
    }
}

// Nur unter sss_schlaf_sperre. Schläft niemand mehr, sieht der Überwacher nach, ob jemand in C feststeckt
static void
sss_schläfer_zählen(int64_t dazu)
{
    __atomic_store_n(&sss_schläfer_anzahl, sss_schläfer_anzahl + dazu, __ATOMIC_SEQ_CST);
    if (sss_schläfer_anzahl == 0 && sss_überwacher_ruht)
    {
        sss_überwacher_ruht = 0;
        sss_bedingung_wecken(&sss_überwacher_weckruf);
    }
}

static int64_t
sss_liste_anzahl(const sss_faser_liste_t* l)
{
    return __atomic_load_n(&l->anzahl, __ATOMIC_SEQ_CST);
}

// Nur unter der Sperre der Liste
static void
sss_liste_anhängen(sss_faser_liste_t* l, sss_faser_t* erste, sss_faser_t* letzte, int64_t anzahl)
{
    letzte->danach = NULL;
    if (l->letzte != NULL) l->letzte->danach = erste; else l->erste = erste;
    l->letzte = letzte;
    __atomic_store_n(&l->anzahl, l->anzahl + anzahl, __ATOMIC_SEQ_CST);
}

// Nur unter der Sperre der Liste: nimmt vorn höchstens `höchstens` ab
static sss_faser_t*
sss_liste_abnehmen(sss_faser_liste_t* l, int64_t höchstens, sss_faser_t** letzte, int64_t* anzahl)
{
    sss_faser_t* erste = l->erste;
    if (erste == NULL || höchstens <= 0) return NULL;
    sss_faser_t* ende = erste;
    int64_t n = 1;
    while (n < höchstens && ende->danach != NULL)
    {
        ende = ende->danach;
        n += 1;
    }
    l->erste = ende->danach;
    if (l->erste == NULL) l->letzte = NULL;
    __atomic_store_n(&l->anzahl, l->anzahl - n, __ATOMIC_SEQ_CST);
    ende->danach = NULL;
    *letzte = ende;
    *anzahl = n;
    return erste;
}

// Weckt einen Arbeiterfaden, wenn einer schläft und keiner mehr sucht. Ein Suchender genügt: Findet er etwas, weckt er den
// nächsten; findet er nichts, sieht er vor dem Einschlafen noch einmal überall nach.
static void
sss_arbeiter_wecken(void)
{
    int64_t keiner = 0;
    if (__atomic_load_n(&sss_schläfer_anzahl, __ATOMIC_SEQ_CST) == 0 ||
        __atomic_load_n(&sss_suchende, __ATOMIC_SEQ_CST) != 0 ||
        !__atomic_compare_exchange_n(&sss_suchende, &keiner, 1, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
    {
        return;
    }
    SSS_FASER_SPERREN(&sss_schlaf_sperre);
    sss_platz_t* a = sss_schläfer;
    if (a != NULL)
    {
        sss_schläfer = a->nächster_schläfer;
        sss_schläfer_zählen(-1);
        a->geweckt = 1;
        a->sucht = 1;
        sss_arbeiter_anstoßen(a);
    }
    SSS_FASER_ENTSPERREN(&sss_schlaf_sperre);
    if (a == NULL) __atomic_fetch_sub(&sss_suchende, 1, __ATOMIC_SEQ_CST);
}

// Ab jetzt darf jeder Arbeiterfaden die Fasern der Kette ausführen
static void
sss_fasern_bereit(sss_faser_t* erste, sss_faser_t* letzte, int64_t anzahl, int gemeinsam)
{
    // Hat er seinen Platz inzwischen verloren, findet sie dort eben der andere
    sss_arbeiter_t* dieser = gemeinsam ? NULL : sss_arbeiter_dieser();
    sss_platz_t* a = dieser != NULL ? dieser->platz : NULL;
    sss_faser_sperre_t* sperre = a != NULL ? &a->sperre : &sss_gemeinsam_sperre;
    SSS_FASER_SPERREN(sperre);
    sss_liste_anhängen(a != NULL ? &a->bereit : &sss_gemeinsam, erste, letzte, anzahl);
    SSS_FASER_ENTSPERREN(sperre);
    sss_arbeiter_wecken();
}
// }}}

// Fristen {{{
// Nur unter sss_fristen_sperre

static void
sss_frist_setzen(int64_t platz, sss_wartender_t* w)
{
    sss_fristen[platz] = w;
    w->frist_platz = platz;
}

static void
sss_frist_einordnen(int64_t platz, sss_wartender_t* w)
{
    while (platz > 0 && sss_fristen[(platz - 1) / 2]->frist > w->frist)
    {
        sss_frist_setzen(platz, sss_fristen[(platz - 1) / 2]);
        platz = (platz - 1) / 2;
    }
    for (;;)
    {
        int64_t kind = platz * 2 + 1;
        if (kind >= sss_fristen_anzahl) break;
        if (kind + 1 < sss_fristen_anzahl && sss_fristen[kind + 1]->frist < sss_fristen[kind]->frist) kind += 1;
        if (sss_fristen[kind]->frist >= w->frist) break;
        sss_frist_setzen(platz, sss_fristen[kind]);
        platz = kind;
    }
    sss_frist_setzen(platz, w);
}

static void
sss_nächste_frist_melden(void)
{
    __atomic_store_n(&sss_nächste_frist, sss_fristen_anzahl > 0 ? sss_fristen[0]->frist : SSS_FASER_NIE, __ATOMIC_SEQ_CST);
}

static void
sss_frist_entfernen(sss_wartender_t* w)
{
    int64_t platz = w->frist_platz;
    w->frist_platz = -1;
    sss_fristen_anzahl -= 1;
    sss_wartender_t* letzter = sss_fristen[sss_fristen_anzahl];
    if (letzter != w) sss_frist_einordnen(platz, letzter);
    sss_nächste_frist_melden();
}

// Sperrt selbst. Schläft schon jemand bis zu einer späteren Frist, muss er neu nachsehen
static void
sss_frist_eintragen(sss_wartender_t* w)
{
    SSS_FASER_SPERREN(&sss_fristen_sperre);
    if (sss_fristen_anzahl == sss_fristen_platz)
    {
        int64_t platz = sss_fristen_platz > 0 ? sss_fristen_platz * 2 : 64;
        sss_wartender_t** mehr = (sss_wartender_t**)realloc(sss_fristen, (size_t)platz * sizeof(sss_wartender_t*));
        if (mehr == NULL) sss_faden_panik("Kein Speicher für die Fristen der Fasern");
        sss_fristen = mehr;
        sss_fristen_platz = platz;
    }
    sss_fristen_anzahl += 1;
    sss_frist_einordnen(sss_fristen_anzahl - 1, w);
    sss_nächste_frist_melden();
    int vorn = w->frist_platz == 0;
    SSS_FASER_ENTSPERREN(&sss_fristen_sperre);
    if (vorn)
    {
        SSS_FASER_SPERREN(&sss_schlaf_sperre);
        int wacht = sss_wächter != NULL;
        if (wacht) sss_arbeiter_anstoßen(sss_wächter);
        SSS_FASER_ENTSPERREN(&sss_schlaf_sperre);
        // Rechnen alle, die wach sind, noch lange, sähe sonst niemand auf die Uhr
        if (!wacht) sss_arbeiter_wecken();
    }
}
// }}}

// Warten und Wecken an einer Adresse {{{

static sss_eimer_t*
sss_eimer_von(const int64_t* adresse)
{
    uint64_t wert = (uint64_t)(uintptr_t)adresse >> 3;
    return &sss_eimer[wert * 0x9E3779B97F4A7C15ULL >> (64 - SSS_FASER_EIMER_BITS)];
}

// Nur unter der Sperre des Eimers: Danach gehört `w` wieder seinem Aufruf, sobald der weiterläuft
static void
sss_wartenden_entnehmen(sss_wartender_t* w)
{
    sss_eimer_t* e = w->eimer;
    if (w->davor != NULL) w->davor->danach = w->danach; else e->erster = w->danach;
    if (w->danach != NULL) w->danach->davor = w->davor; else e->letzter = w->davor;
    __atomic_fetch_sub(&e->wartende, 1, __ATOMIC_SEQ_CST);
    w->fertig = 1;
}

// Wartet, solange an `adresse` der Wert `erwartet` steht, bis jemand dort weckt: `nanos` < 0 ohne Ende. Liefert 0, wenn die
// Zeit um ist, sonst 1. Kann auch ohne Wecken zurückkehren. `abbruch`: NULL oder ein Zeichen; steht dort nicht 0, wartet
// niemand.
static int64_t
sss_adresse_warten(const int64_t* adresse, int64_t erwartet, int64_t nanos, const int32_t* abbruch)
{
    if (nanos == 0) return __atomic_load_n(adresse, __ATOMIC_SEQ_CST) != erwartet;
    sss_faser_t* f = sss_faser_diese();
    if (f != NULL && f->zusammengehalten > 0) sss_faden_panik(SSS_FASER_MELDUNG_WARTEN);

    sss_eimer_t* e = sss_eimer_von(adresse);
    int64_t frist = nanos < 0 ? SSS_FASER_NIE : sss_faser_frist(nanos);
    // Erst zählen, dann nachsehen; wer weckt, ändert erst den Wert und sieht dann auf die Zahl. So geht kein Wecken verloren
    __atomic_fetch_add(&e->wartende, 1, __ATOMIC_SEQ_CST);
    SSS_FASER_SPERREN(&e->sperre);
    if (__atomic_load_n(adresse, __ATOMIC_SEQ_CST) != erwartet ||
        (abbruch != NULL && __atomic_load_n(abbruch, __ATOMIC_SEQ_CST) != 0))
    {
        SSS_FASER_ENTSPERREN(&e->sperre);
        __atomic_fetch_sub(&e->wartende, 1, __ATOMIC_SEQ_CST);
        return 1;
    }
    sss_wartender_t w = { .adresse = adresse, .eimer = e, .davor = e->letzter, .frist = frist, .frist_platz = -1,
        .abbruch = abbruch };
    if (e->letzter != NULL) e->letzter->danach = &w; else e->erster = &w;
    e->letzter = &w;

    if (f != NULL)
    {
        w.faser = f;
        if (frist != SSS_FASER_NIE) sss_frist_eintragen(&w);
        f->sperre = &e->sperre;
        sss_faser_anhalten(f, SSS_FASER_PARKT);
        return !w.abgelaufen;
    }

    sss_faser_bedingung_t weckruf;
    sss_bedingung_init(&weckruf);
    w.weckruf = &weckruf;
    while (!w.fertig)
    {
        if (frist != SSS_FASER_NIE && sss_faser_jetzt() >= frist)
        {
            sss_wartenden_entnehmen(&w);
            w.abgelaufen = 1;
            break;
        }
        sss_bedingung_warten(&weckruf, &e->sperre, frist);
    }
    SSS_FASER_ENTSPERREN(&e->sperre);
#if !defined(_WIN32) && !defined(WIN32)
    pthread_cond_destroy(&weckruf);
#endif
    return !w.abgelaufen;
}

// Weckt höchstens `anzahl` von denen, die in `e` auf `adresse` warten, den ältesten zuerst; mit `abbruch` stattdessen die, die
// dieses Zeichen angegeben haben
static void
sss_eimer_wecken(sss_eimer_t* e, const int64_t* adresse, const int32_t* abbruch, int64_t anzahl)
{
    __atomic_thread_fence(__ATOMIC_SEQ_CST);
    if (__atomic_load_n(&e->wartende, __ATOMIC_SEQ_CST) == 0) return;

    sss_faser_t* erste = NULL;
    sss_faser_t* letzte = NULL;
    int64_t fasern = 0;
    SSS_FASER_SPERREN(&e->sperre);
    sss_wartender_t* w = e->erster;
    while (w != NULL && anzahl > 0)
    {
        sss_wartender_t* danach = w->danach;
        if (abbruch != NULL ? w->abbruch == abbruch : w->adresse == adresse)
        {
            anzahl -= 1;
            sss_wartenden_entnehmen(w);
            if (w->faser != NULL)
            {
                if (w->frist != SSS_FASER_NIE)
                {
                    SSS_FASER_SPERREN(&sss_fristen_sperre);
                    sss_frist_entfernen(w);
                    SSS_FASER_ENTSPERREN(&sss_fristen_sperre);
                }
                w->faser->danach = NULL;
                if (letzte != NULL) letzte->danach = w->faser; else erste = w->faser;
                letzte = w->faser;
                fasern += 1;
            }
            else
            {
                sss_bedingung_wecken(w->weckruf);
            }
        }
        w = danach;
    }
    SSS_FASER_ENTSPERREN(&e->sperre);
    if (erste != NULL) sss_fasern_bereit(erste, letzte, fasern, 0);
}

// Den Wert an `adresse` hat der Aufrufer vorher geändert. Sie selbst wird nicht gelesen, ihr Speicher darf schon frei sein
static void
sss_adresse_wecken(const int64_t* adresse, int64_t anzahl)
{
    sss_eimer_wecken(sss_eimer_von(adresse), adresse, NULL, anzahl);
}

#if defined(SSS_FASER_VM)
// Weckt alle, die mit `abbruch` warten; dort steht vorher etwas anderes als 0
static void
sss_abbruch_wecken(const int32_t* abbruch)
{
    for (int i = 0; i < SSS_FASER_EIMER; ++i)
    {
        sss_eimer_wecken(&sss_eimer[i], NULL, abbruch, INT64_MAX);
    }
}
#else
int64_t
sss_rt_adresse_warten(const int64_t* adresse, int64_t erwartet, int64_t nanos)
{
    return sss_adresse_warten(adresse, erwartet, nanos, NULL);
}

void
sss_rt_adresse_wecken(const int64_t* adresse, int64_t anzahl)
{
    sss_adresse_wecken(adresse, anzahl);
}
#endif

// Macht die Fasern bereit, deren Frist um ist
static void
sss_fristen_prüfen(void)
{
    for (;;)
    {
        int64_t jetzt = sss_faser_jetzt();
        sss_eimer_t* e = NULL;
        SSS_FASER_SPERREN(&sss_fristen_sperre);
        if (sss_fristen_anzahl > 0 && sss_fristen[0]->frist <= jetzt) e = sss_fristen[0]->eimer;
        SSS_FASER_ENTSPERREN(&sss_fristen_sperre);
        if (e == NULL) return;

        // In der anderen Reihenfolge noch einmal: Wer inzwischen geweckt wurde, steht nicht mehr in der Halde, und sein
        // Eintrag ist fort. Was oben steht, lebt, solange die Fristen gesperrt sind.
        sss_faser_t* f = NULL;
        SSS_FASER_SPERREN(&e->sperre);
        SSS_FASER_SPERREN(&sss_fristen_sperre);
        sss_wartender_t* w = sss_fristen_anzahl > 0 ? sss_fristen[0] : NULL;
        if (w != NULL && w->eimer == e && w->frist <= jetzt)
        {
            sss_frist_entfernen(w);
            sss_wartenden_entnehmen(w);
            w->abgelaufen = 1;
            f = w->faser;
        }
        SSS_FASER_ENTSPERREN(&sss_fristen_sperre);
        SSS_FASER_ENTSPERREN(&e->sperre);
        if (f != NULL) sss_fasern_bereit(f, f, 1, 0);
    }
}
// }}}

// Netzabfrage: Punkte und Meldungen {{{

static void
sss_netz_melden(int64_t* wort)
{
    __atomic_fetch_add(wort, 1, __ATOMIC_SEQ_CST);
    sss_adresse_wecken(wort, INT64_MAX);
}

static void
sss_netz_zustellen(const sss_netzereignis_t* ereignisse, int anzahl)
{
    for (int i = 0; i < anzahl; ++i)
    {
#if defined(_WIN32) || defined(WIN32)
        uint8_t* stelle = (uint8_t*)ereignisse[i].lpOverlapped - offsetof(sss_netzpunkt_t, überlappt);
        sss_netz_melden(&((sss_netzpunkt_t*)(void*)stelle)->lesen);
#elif SSS_NETZ
        sss_netzpunkt_t* p = (sss_netzpunkt_t*)ereignisse[i].data.ptr;
        uint32_t was = ereignisse[i].events;
        if ((was & (EPOLLIN | EPOLLRDHUP | EPOLLHUP | EPOLLERR)) != 0) sss_netz_melden(&p->lesen);
        if ((was & (EPOLLOUT | EPOLLHUP | EPOLLERR)) != 0) sss_netz_melden(&p->schreiben);
#else
        (void)ereignisse;
#endif
    }
}

// Sieht nach, ohne zu warten; nur nötig, solange kein Wächter am Anschluss schläft
static void
sss_netz_nachsehen(void)
{
    sss_netzereignis_t ereignisse[SSS_NETZ_EREIGNISSE];
    int zeichen = 0;
    int anzahl = sss_netz_holen(ereignisse, 0, &zeichen);
    if (zeichen)
    {
        // Inzwischen kann sich einer hingelegt haben; dann galt das Zeichen ihm
        SSS_FASER_SPERREN(&sss_schlaf_sperre);
        if (sss_wächter != NULL && sss_wächter->am_netz) sss_netz_anstoßen();
        SSS_FASER_ENTSPERREN(&sss_schlaf_sperre);
    }
    sss_netz_zustellen(ereignisse, anzahl);
}

static sss_netzpunkt_t*
sss_netzpunkt_nehmen(void)
{
    SSS_FASER_SPERREN(&sss_netz_sperre);
    if (sss_netz_vorrat == NULL)
    {
        sss_netzblock_t* b = (sss_netzblock_t*)calloc(1, sizeof(sss_netzblock_t));
        if (b != NULL)
        {
            b->danach = sss_netzblöcke;
            sss_netzblöcke = b;
            for (int i = 0; i < SSS_NETZ_BLOCK; ++i)
            {
                b->punkte[i].danach = sss_netz_vorrat;
                sss_netz_vorrat = &b->punkte[i];
            }
        }
    }
    sss_netzpunkt_t* p = sss_netz_vorrat;
    if (p != NULL) sss_netz_vorrat = p->danach;
    SSS_FASER_ENTSPERREN(&sss_netz_sperre);
    return p;
}

static void
sss_netzpunkt_abgeben(sss_netzpunkt_t* p)
{
    SSS_FASER_SPERREN(&sss_netz_sperre);
    p->danach = sss_netz_vorrat;
    sss_netz_vorrat = p;
    SSS_FASER_ENTSPERREN(&sss_netz_sperre);
}

static int64_t
sss_netz_anmelden(int64_t argument)
{
#if defined(_WIN32) || defined(WIN32)
    HANDLE sockel = (HANDLE)(intptr_t)argument;
    if (CreateIoCompletionPort(sockel, sss_netz_anschluss, 0, 0) == NULL) return (int64_t)GetLastError();
    // Was sofort fertig ist, braucht keine Meldung. Kommt sie trotzdem, stört sie nicht
    SetFileCompletionNotificationModes(sockel, FILE_SKIP_COMPLETION_PORT_ON_SUCCESS | FILE_SKIP_SET_EVENT_ON_HANDLE);
    return 0;
#elif SSS_NETZ
    sss_netzpunkt_t* p = (sss_netzpunkt_t*)(intptr_t)argument;
    struct epoll_event e = { .events = EPOLLIN | EPOLLOUT | EPOLLRDHUP | EPOLLET, .data.ptr = p };
    if (epoll_ctl(sss_netz_anschluss, EPOLL_CTL_ADD, (int)p->sockel, &e) == 0) return 0;
    // Nach dem Verbinden bekommt der Sockel einen anderen Punkt
    if (errno == EEXIST && epoll_ctl(sss_netz_anschluss, EPOLL_CTL_MOD, (int)p->sockel, &e) == 0) return 0;
    return errno;
#else
    (void)argument;
    return ENOSYS;
#endif
}

#if defined(_WIN32) || defined(WIN32)
static VOID CALLBACK
sss_netz_ereignis_da(PTP_CALLBACK_INSTANCE lauf, PVOID punkt, PTP_WAIT beobachter, TP_WAIT_RESULT warum)
{
    (void)lauf; (void)beobachter; (void)warum;
    sss_netz_melden(&((sss_netzpunkt_t*)punkt)->lesen);
}

// Setzt sich beim Melden selbst zurück, damit zwischen Nachsehen und neuem Beobachten nichts verloren geht
static int64_t
sss_netz_ereignis(sss_netzpunkt_t* p)
{
    if (p->ereignis == NULL) p->ereignis = CreateEventW(NULL, FALSE, FALSE, NULL);
    if (p->ereignis != NULL && p->beobachter == NULL) p->beobachter = CreateThreadpoolWait(sss_netz_ereignis_da, p, NULL);
    return p->beobachter != NULL ? (int64_t)(intptr_t)p->ereignis : 0;
}
#endif

#if defined(SSS_FASER_VM)
// Bricht ab, was noch nach `von` bis vor `bis` schreiben will, und wartet, bis das Betriebssystem den Speicher in Ruhe lässt;
// 0: Das dauert zu lange
static int
sss_netz_abbrechen(const void* von, const void* bis)
{
#if defined(_WIN32) || defined(WIN32)
    int64_t ende = sss_faser_jetzt() + SSS_NETZ_GEDULD;
    for (int runde = 0; sss_netz_bereit() && sss_faser_jetzt() < ende; ++runde)
    {
        int offen = 0;
        SSS_FASER_SPERREN(&sss_netz_sperre);
        for (sss_netzblock_t* b = sss_netzblöcke; b != NULL; b = b->danach)
        {
            for (int i = 0; i < SSS_NETZ_BLOCK; ++i)
            {
                sss_netzpunkt_t* p = &b->punkte[i];
                if (__atomic_load_n(&p->überlappt.Internal, __ATOMIC_SEQ_CST) != (ULONG_PTR)STATUS_PENDING) continue;
                uintptr_t ziel = (uintptr_t)__atomic_load_n(&p->vorgang, __ATOMIC_SEQ_CST);
                if (ziel < (uintptr_t)von || ziel >= (uintptr_t)bis) continue;
                offen = 1;
                if (runde == 0) CancelIoEx((HANDLE)(uintptr_t)p->sockel, &p->überlappt);
            }
        }
        SSS_FASER_ENTSPERREN(&sss_netz_sperre);
        if (!offen) return 1;
        Sleep(1);
    }
    return !sss_netz_bereit();
#else
    (void)von; (void)bis; // zwischen zwei Versuchen läuft dort im Betriebssystem nichts
    return 1;
#endif
}
#endif
// }}}

// Arbeiterfäden {{{

static int
sss_irgendwo_bereit(void)
{
    if (sss_liste_anzahl(&sss_gemeinsam) > 0) return 1;
    for (int i = 0; i < sss_plätze_anzahl; ++i)
    {
        if (sss_liste_anzahl(&sss_plätze[i].bereit) > 0) return 1;
    }
    return 0;
}

static sss_faser_t*
sss_aus_liste(sss_faser_sperre_t* sperre, sss_faser_liste_t* liste)
{
    if (sss_liste_anzahl(liste) == 0) return NULL;
    sss_faser_t* letzte = NULL;
    int64_t anzahl = 0;
    SSS_FASER_SPERREN(sperre);
    sss_faser_t* f = sss_liste_abnehmen(liste, 1, &letzte, &anzahl);
    SSS_FASER_ENTSPERREN(sperre);
    return f;
}

// Nimmt einem anderen Arbeiterfaden die halbe Liste ab; die erste Faser daraus läuft gleich
static sss_faser_t*
sss_stehlen(sss_platz_t* a)
{
    a->zufall = a->zufall * 1664525u + 1013904223u;
    uint32_t ab = (a->zufall >> 8) % (uint32_t)sss_plätze_anzahl;
    for (int i = 0; i < sss_plätze_anzahl; ++i)
    {
        sss_platz_t* b = &sss_plätze[(ab + (uint32_t)i) % (uint32_t)sss_plätze_anzahl];
        if (b == a || sss_liste_anzahl(&b->bereit) == 0) continue;
        sss_faser_t* letzte = NULL;
        int64_t anzahl = 0;
        SSS_FASER_SPERREN(&b->sperre);
        int64_t hälfte = (b->bereit.anzahl + 1) / 2;
        sss_faser_t* f = sss_liste_abnehmen(&b->bereit, hälfte < SSS_FASER_STEHLEN ? hälfte : SSS_FASER_STEHLEN, &letzte, &anzahl);
        SSS_FASER_ENTSPERREN(&b->sperre);
        if (f == NULL) continue;
        if (anzahl > 1)
        {
            sss_faser_t* rest = f->danach;
            SSS_FASER_SPERREN(&a->sperre);
            sss_liste_anhängen(&a->bereit, rest, letzte, anzahl - 1);
            SSS_FASER_ENTSPERREN(&a->sperre);
        }
        return f;
    }
    return NULL;
}

static void
sss_arbeiter_schlafen(sss_platz_t* a)
{
    SSS_FASER_SPERREN(&sss_schlaf_sperre);
    a->geweckt = 0;
    a->nächster_schläfer = sss_schläfer;
    sss_schläfer = a;
    sss_schläfer_zählen(1);
    if (a->sucht)
    {
        a->sucht = 0;
        __atomic_fetch_sub(&sss_suchende, 1, __ATOMIC_SEQ_CST);
    }
    __atomic_thread_fence(__ATOMIC_SEQ_CST);

    // Ab hier sieht ihn jeder, der etwas bereit macht. Was vorher kam, findet er selbst
    sss_netzereignis_t ereignisse[SSS_NETZ_EREIGNISSE];
    int ereignis_anzahl = 0;
    while (!a->geweckt && ereignis_anzahl == 0 && !sss_irgendwo_bereit())
    {
        int64_t frist = __atomic_load_n(&sss_nächste_frist, __ATOMIC_SEQ_CST);
        int netz = sss_netz_bereit();
        int wacht = (netz || frist != SSS_FASER_NIE) && (sss_wächter == NULL || sss_wächter == a);
        if (wacht && frist != SSS_FASER_NIE && sss_faser_jetzt() >= frist) break;
        sss_wächter = wacht ? a : (sss_wächter == a ? NULL : sss_wächter);
        if (wacht && netz)
        {
            a->am_netz = 1;
            __atomic_store_n(&sss_wächter_am_netz, 1, __ATOMIC_SEQ_CST);
            SSS_FASER_ENTSPERREN(&sss_schlaf_sperre);
            int zeichen = 0;
            ereignis_anzahl = sss_netz_holen(ereignisse, frist, &zeichen);
            SSS_FASER_SPERREN(&sss_schlaf_sperre);
            __atomic_store_n(&sss_wächter_am_netz, 0, __ATOMIC_SEQ_CST);
            a->am_netz = 0;
            a->angestoßen = 0;
        }
        else
        {
            sss_bedingung_warten(&a->weckruf, &sss_schlaf_sperre, wacht ? frist : SSS_FASER_NIE);
        }
    }
    if (sss_wächter == a) sss_wächter = NULL;
    if (!a->geweckt)
    {
        sss_platz_t** stelle = &sss_schläfer;
        while (*stelle != a) stelle = &(*stelle)->nächster_schläfer;
        *stelle = a->nächster_schläfer;
        sss_schläfer_zählen(-1);
    }
    SSS_FASER_ENTSPERREN(&sss_schlaf_sperre);
    sss_netz_zustellen(ereignisse, ereignis_anzahl);
}

static sss_faser_t*
sss_nächste_faser(sss_platz_t* a)
{
    for (;;)
    {
        int64_t frist = __atomic_load_n(&sss_nächste_frist, __ATOMIC_RELAXED);
        if (frist != SSS_FASER_NIE && sss_faser_jetzt() >= frist) sss_fristen_prüfen();

        a->runde += 1;
        sss_faser_t* f = NULL;
        int netz_offen = sss_netz_bereit() && !__atomic_load_n(&sss_wächter_am_netz, __ATOMIC_SEQ_CST);
        if (a->runde % SSS_FASER_GEMEINSAM == 0)
        {
            if (netz_offen) sss_netz_nachsehen();
            f = sss_aus_liste(&sss_gemeinsam_sperre, &sss_gemeinsam);
        }
        if (f == NULL) f = sss_aus_liste(&a->sperre, &a->bereit);
        if (f == NULL) f = sss_aus_liste(&sss_gemeinsam_sperre, &sss_gemeinsam);
        if (f == NULL && netz_offen)
        {
            sss_netz_nachsehen();
            f = sss_aus_liste(&a->sperre, &a->bereit);
        }
        if (f == NULL) f = sss_stehlen(a);
        if (f != NULL)
        {
            if (a->sucht)
            {
                a->sucht = 0;
                __atomic_fetch_sub(&sss_suchende, 1, __ATOMIC_SEQ_CST);
                // Jemand muss weitersuchen, und jemand muss auf die nächste Frist und auf das Netz achten
                if (sss_irgendwo_bereit() || __atomic_load_n(&sss_nächste_frist, __ATOMIC_SEQ_CST) != SSS_FASER_NIE ||
                    (sss_netz_bereit() && !__atomic_load_n(&sss_wächter_am_netz, __ATOMIC_SEQ_CST)))
                {
                    sss_arbeiter_wecken();
                }
            }
            return f;
        }
        sss_arbeiter_schlafen(a);
    }
}

static void
sss_faser_ausführen(sss_arbeiter_t* a, sss_faser_t* f)
{
    sss_rt_zustand_setzen(&f->zustand);
    f->arbeiter = a;
    a->läuft = f;
    __atomic_store_n(&a->stand->in_c, 0, __ATOMIC_RELAXED);
    __atomic_store_n(&a->stand->ersetzt, 0, __ATOMIC_RELAXED);
    sss_platz_t* p = a->platz;
    uint64_t lauf = __atomic_load_n(&p->lauf, __ATOMIC_RELAXED) + 1;
    __atomic_store_n(&p->lauf, lauf, __ATOMIC_RELEASE);
#if defined(SSS_FASER_ASAN)
    __sanitizer_start_switch_fiber(&a->asan_ablage, f->stapel_unten, f->stapel_größe);
#endif
#if defined(_WIN32) || defined(WIN32)
    SwitchToFiber(f->kontext);
#else
    sss_faser_stapel_wechseln(&a->kontext, f->kontext);
#endif
#if defined(SSS_FASER_ASAN)
    __sanitizer_finish_switch_fiber(a->asan_ablage, NULL, NULL);
#endif
    a->läuft = NULL;
    sss_rt_zustand_lesen(&f->zustand);
    uint64_t erwartet = lauf;
    if (!__atomic_compare_exchange_n(&p->lauf, &erwartet, lauf + 1, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) a->platz = NULL;

    // Nach dem letzten Schritt jedes Zweigs kann `f` schon auf einem anderen Arbeiterfaden laufen
    switch (f->grund)
    {
        case SSS_FASER_PARKT:
            SSS_FASER_ENTSPERREN(f->sperre);
            break;
        case SSS_FASER_GIBT_NACH:
            sss_fasern_bereit(f, f, 1, 1);
            break;
        case SSS_FASER_FERTIG:
            sss_faser_zurücklegen(f);
            __atomic_fetch_sub(&sss_fasern_lebend, 1, __ATOMIC_ACQ_REL);
            break;
    }
}

#if defined(_WIN32) || defined(WIN32)
// Ohne das endete das Programm wortlos. Es bleiben SSS_FASER_ÜBERLAUF Bytes, zu wenig für fprintf
static LONG CALLBACK
sss_faser_ausnahme(EXCEPTION_POINTERS* ausnahme)
{
    if (ausnahme->ExceptionRecord->ExceptionCode != STATUS_STACK_OVERFLOW || sss_faser_diese() == NULL)
    {
        return EXCEPTION_CONTINUE_SEARCH;
    }
    static const char meldung[] = "Laufzeitfehler: Stapelüberlauf in einer Faser\n";
    DWORD geschrieben = 0;
    WriteFile(GetStdHandle(STD_ERROR_HANDLE), meldung, (DWORD)sizeof(meldung) - 1, &geschrieben, NULL);
    TerminateProcess(GetCurrentProcess(), 1);
    return EXCEPTION_CONTINUE_SEARCH;
}
#else
static struct sigaction sss_signal_vorher;

static void
sss_faser_signal(int signal, siginfo_t* angaben, void* kontext)
{
    (void)kontext;
    sss_faser_t* f = sss_faser_diese();
    uint8_t* stelle = (uint8_t*)angaben->si_addr;
    if (f != NULL && stelle >= f->bereich && stelle < f->bereich + SSS_FASER_SCHUTZ)
    {
        static const char meldung[] = "Laufzeitfehler: Stapelüberlauf in einer Faser\n";
        ssize_t egal = write(2, meldung, sizeof(meldung) - 1);
        (void)egal;
        _exit(1);
    }
    // Alles andere wie ohne uns: Derselbe Befehl löst das Signal gleich noch einmal aus
    sigaction(signal, &sss_signal_vorher, NULL);
}
#endif

// Wartet auf einen Platz; 0: Es warten schon genug andere, dieser Arbeiterfaden kann enden
static int
sss_arbeiter_ruhen(sss_arbeiter_t* a)
{
    SSS_FASER_SPERREN(&sss_ersatz_sperre);
    // Ein neuer kann seinen Platz schon haben, bevor er hier ankommt
    int bleiben = a->platz != NULL || a->neu || sss_ersatz_anzahl < SSS_ERSATZ_VORRAT;
    if (bleiben && a->platz == NULL && !a->neu)
    {
        a->danach = sss_ersatz;
        sss_ersatz = a;
        sss_ersatz_anzahl += 1;
    }
    a->neu = 0;
    while (bleiben && a->platz == NULL)
    {
        sss_bedingung_warten(&a->weckruf, &sss_ersatz_sperre, SSS_FASER_NIE);
    }
    if (!bleiben) sss_arbeiter_anzahl -= 1;
    SSS_FASER_ENTSPERREN(&sss_ersatz_sperre);
    return bleiben;
}

static void
sss_arbeiter_laufen(sss_arbeiter_t* a)
{
    sss_arbeiter_eigener = a;
#if !defined(SSS_FASER_VM)
    sss_eigene_kennung = SSS_FADEN_KENNUNG_FASER;
#endif
#if defined(_WIN32) || defined(WIN32)
    a->kontext = ConvertThreadToFiberEx(NULL, FIBER_FLAG_FLOAT_SWITCH);
    if (a->kontext == NULL) sss_faden_panik("Ein Arbeiterfaden für Fasern ließ sich nicht einrichten");
#else
    // Auf dem vollen Stapel der Faser könnte ein Signal nichts mehr melden
    size_t größe = (size_t)SIGSTKSZ < 65536 ? 65536 : (size_t)SIGSTKSZ;
    a->signalstapel = malloc(größe);
    stack_t eigener = { .ss_sp = a->signalstapel, .ss_size = größe };
    if (eigener.ss_sp != NULL) sigaltstack(&eigener, NULL);
#endif
#if defined(_WIN32) || defined(WIN32)
    a->faden = OpenThread(THREAD_SUSPEND_RESUME | THREAD_GET_CONTEXT | THREAD_SET_CONTEXT, FALSE, GetCurrentThreadId());
#else
    a->faden = pthread_self();
#endif
    __atomic_store_n(&a->stand, sss_fremd_stand_dieser(), __ATOMIC_RELEASE);
    while (__atomic_load_n(&a->platz, __ATOMIC_ACQUIRE) != NULL || sss_arbeiter_ruhen(a))
    {
        sss_faser_ausführen(a, sss_nächste_faser(a->platz));
    }

    // Ohne Platz kennt ihn niemand mehr
    sss_arbeiter_eigener = NULL;
#if defined(_WIN32) || defined(WIN32)
    ConvertFiberToThread();
    if (a->faden != NULL) CloseHandle(a->faden);
#else
    stack_t keiner = { .ss_flags = SS_DISABLE };
    sigaltstack(&keiner, NULL);
    free(a->signalstapel);
    pthread_cond_destroy(&a->weckruf);
#endif
    free(a);
}

#if defined(_WIN32) || defined(WIN32)
static unsigned __stdcall
sss_arbeiter_einstieg(void* arbeiter)
{
    sss_arbeiter_laufen((sss_arbeiter_t*)arbeiter);
    return 0;
}
#else
static void*
sss_arbeiter_einstieg(void* arbeiter)
{
    sss_arbeiter_laufen((sss_arbeiter_t*)arbeiter);
    return NULL;
}
#endif

#if defined(_WIN32) || defined(WIN32)
typedef unsigned (__stdcall *sss_hilfsfaden_t)(void*);
#else
typedef void* (*sss_hilfsfaden_t)(void*);
#endif

static int
sss_hilfsfaden_starten(sss_hilfsfaden_t einstieg, void* daten)
{
#if defined(_WIN32) || defined(WIN32)
    uintptr_t faden = _beginthreadex(NULL, (unsigned)SSS_FASER_ARBEITER_MIN, einstieg, daten,
        STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
    if (faden == 0) return 0;
    CloseHandle((HANDLE)faden);
    return 1;
#else
    pthread_attr_t merkmale;
    if (pthread_attr_init(&merkmale) != 0) return 0;
    pthread_t faden;
    int gut = pthread_attr_setstacksize(&merkmale, (size_t)SSS_FASER_ARBEITER_MIN) == 0 &&
        pthread_attr_setdetachstate(&merkmale, PTHREAD_CREATE_DETACHED) == 0 &&
        pthread_create(&faden, &merkmale, einstieg, daten) == 0;
    pthread_attr_destroy(&merkmale);
    return gut;
#endif
}

// NULL: geht nicht. Ohne `p` wartet er, bis ihm jemand einen Platz gibt
static sss_arbeiter_t*
sss_arbeiter_starten(sss_platz_t* p)
{
    sss_arbeiter_t* a = (sss_arbeiter_t*)calloc(1, sizeof(sss_arbeiter_t));
    if (a == NULL) return NULL;
    sss_bedingung_init(&a->weckruf);
    a->platz = p;
    a->neu = p == NULL;
    if (p != NULL) p->arbeiter = a;
    if (sss_hilfsfaden_starten(sss_arbeiter_einstieg, a)) return a;
    if (p != NULL) p->arbeiter = NULL;
#if !defined(_WIN32) && !defined(WIN32)
    pthread_cond_destroy(&a->weckruf);
#endif
    free(a);
    return NULL;
}
// }}}

// Unterbrechen {{{
// Der Überwacher hält eine Faser mitten im Code aus SSS an: unter Linux mit einem Signal, unter Windows mit SuspendThread. Der
// Faden macht dann in sss_faser_unterbrochen_einstieg weiter, und der hält die Faser an wie Nachgeben. Erlaubt ist das nur
// zwischen sss_code_anfang und sss_code_ende: In C, in der Laufzeit und im Zeitplaner hängt etwas am Faden oder an einer Sperre.
//
// Erzeugtes C (d/erweiterungen/clang.c) nennt keinen Bereich, denn es behält fadenlokale Adressen. Es fragt selbst an jeder
// Schleife nach `sss_rt_faser_bitte`.

#if defined(SSS_FASER_VM)
static
#endif
int32_t sss_rt_faser_bitte = 0; // atomar: Ein Arbeiterfaden soll sss_rt_faser_unterbrechen rufen

#if !defined(SSS_FASER_VM)
static uint64_t sss_code_anfang = 0;
static uint64_t sss_code_ende = 0;

// Nennt vor jeder neuen Faser den Code, in dem sie unterbrochen werden darf
void
sss_rt_faser_code(const void* anfang, const void* ende)
{
    if (__atomic_load_n(&sss_code_ende, __ATOMIC_ACQUIRE) != 0) return;
    __atomic_store_n(&sss_code_anfang, (uint64_t)(uintptr_t)anfang, __ATOMIC_RELAXED);
    __atomic_store_n(&sss_code_ende, (uint64_t)(uintptr_t)ende, __ATOMIC_RELEASE);
}

void
sss_rt_faser_unterbrechen(void)
{
    sss_arbeiter_t* a = sss_arbeiter_dieser();
    if (a == NULL || a->platz == NULL) return;
    uint64_t lauf = __atomic_load_n(&a->platz->lauf, __ATOMIC_RELAXED);
    if (__atomic_load_n(&a->platz->bitte, __ATOMIC_RELAXED) != lauf) return;
    __atomic_fetch_add(&sss_unterbrechungen, 1, __ATOMIC_RELAXED);
    sss_faser_aus_c();
}
#endif

#if SSS_FASER_SIGNALE
#define SSS_XSAVE_PLATZ 2816 // Kopf und alle Teile bis AVX-512
#define SSS_XSAVE_TEILE 0xE7 // x87, SSE, AVX und die drei von AVX-512
__attribute__((used)) uint32_t sss_xsave_maske = 0; // 0: Der Prozessor kann es nicht, dann wird niemand unterbrochen

static void
sss_cpuid(uint32_t blatt, uint32_t teil, uint32_t r[4])
{
    __asm__ volatile("cpuid" : "=a"(r[0]), "=b"(r[1]), "=c"(r[2]), "=d"(r[3]) : "a"(blatt), "c"(teil));
}

// Ob die Faser `f` an der Stelle `rip` stehen bleiben darf. Nur auf ihrem Faden oder solange er angehalten ist
static int
sss_unterbrechbar(const sss_arbeiter_t* a, uint64_t rip)
{
    const sss_faser_t* f = a->läuft;
    return rip >= __atomic_load_n(&sss_code_anfang, __ATOMIC_RELAXED) && rip < __atomic_load_n(&sss_code_ende, __ATOMIC_ACQUIRE) &&
        f != NULL && f->zusammengehalten == 0 && f->am_faden == 0 && __atomic_load_n(&a->stand->in_c, __ATOMIC_RELAXED) == 0;
}

__attribute__((used)) void
sss_faser_unterbrochen(uint64_t* weiter)
{
    sss_arbeiter_t* a = sss_arbeiter_dieser();
    *weiter = a->unterbrochen_bei;
    __atomic_fetch_add(&sss_unterbrechungen, 1, __ATOMIC_RELAXED);
    sss_faser_anhalten(a->läuft, SSS_FASER_GIBT_NACH);
}

// Sichert alle Register samt Flags und Bündeln. Der erste Befehl liest, was oben auf dem Stapel steht, bevor er schreibt: So
// trifft er unter Windows die Schutzseite, auch wenn die Routine ihren Rahmen gerade erst angelegt und noch nicht berührt hat.
void sss_faser_unterbrochen_einstieg(void);
__asm__(
    ".text\n"
    ".p2align 4\n"
    ".globl sss_faser_unterbrochen_einstieg\n"
#if defined(_WIN32) || defined(WIN32)
    ".def sss_faser_unterbrochen_einstieg; .scl 2; .type 32; .endef\n"
#else
    ".hidden sss_faser_unterbrochen_einstieg\n"
    ".hidden sss_faser_unterbrochen\n"
    ".hidden sss_xsave_maske\n"
    ".type sss_faser_unterbrochen_einstieg, @function\n"
#endif
    "sss_faser_unterbrochen_einstieg:\n"
    "    pushq (%rsp)\n" // Platz für die Rücksprungadresse
    "    pushfq\n"
    "    pushq %rax\n"
    "    pushq %rcx\n"
    "    pushq %rdx\n"
    "    pushq %rbx\n"
    "    pushq %rbp\n"
    "    pushq %rsi\n"
    "    pushq %rdi\n"
    "    pushq %r8\n"
    "    pushq %r9\n"
    "    pushq %r10\n"
    "    pushq %r11\n"
    "    pushq %r12\n"
    "    pushq %r13\n"
    "    pushq %r14\n"
    "    pushq %r15\n"
    "    movq %rsp, %rbp\n"
    "    cld\n"
    "    subq $2816, %rsp\n"
    "    andq $-64, %rsp\n"
    "    xorl %eax, %eax\n"
    "    movq %rax, 512(%rsp)\n" // der Kopf muss vorher leer sein
    "    movq %rax, 520(%rsp)\n"
    "    movq %rax, 528(%rsp)\n"
    "    movq %rax, 536(%rsp)\n"
    "    movq %rax, 544(%rsp)\n"
    "    movq %rax, 552(%rsp)\n"
    "    movq %rax, 560(%rsp)\n"
    "    movq %rax, 568(%rsp)\n"
    "    movl sss_xsave_maske(%rip), %eax\n"
    "    xorl %edx, %edx\n"
    "    xsave64 (%rsp)\n"
#if defined(_WIN32) || defined(WIN32)
    "    leaq 128(%rbp), %rcx\n"
#else
    "    leaq 128(%rbp), %rdi\n"
#endif
    "    subq $64, %rsp\n" // Schattenraum
    "    callq sss_faser_unterbrochen\n"
    "    addq $64, %rsp\n"
    "    movl sss_xsave_maske(%rip), %eax\n"
    "    xorl %edx, %edx\n"
    "    xrstor64 (%rsp)\n"
    "    movq %rbp, %rsp\n"
    "    popq %r15\n"
    "    popq %r14\n"
    "    popq %r13\n"
    "    popq %r12\n"
    "    popq %r11\n"
    "    popq %r10\n"
    "    popq %r9\n"
    "    popq %r8\n"
    "    popq %rdi\n"
    "    popq %rsi\n"
    "    popq %rbp\n"
    "    popq %rbx\n"
    "    popq %rdx\n"
    "    popq %rcx\n"
    "    popq %rax\n"
    "    popfq\n"
    "    retq\n"
#if !defined(_WIN32) && !defined(WIN32)
    ".size sss_faser_unterbrochen_einstieg, .-sss_faser_unterbrochen_einstieg\n"
#endif
);

#if !defined(_WIN32) && !defined(WIN32)
#define SSS_UNTERBRECHEN_SIGNAL SIGURG // wie Go: Ohne Behandlung bewirkt es nichts
#define SSS_REG_RSP 15 // REG_RSP und REG_RIP gibt es nur mit _GNU_SOURCE
#define SSS_REG_RIP 16
static struct sigaction sss_unterbrechen_vorher;

static void
sss_unterbrechen_signal(int signal, siginfo_t* angaben, void* kontext)
{
    sss_arbeiter_t* a = sss_arbeiter_dieser();
    if (a == NULL)
    {
        // Nicht von uns
        if (sss_unterbrechen_vorher.sa_flags & SA_SIGINFO) sss_unterbrechen_vorher.sa_sigaction(signal, angaben, kontext);
        else if (sss_unterbrechen_vorher.sa_handler != SIG_DFL && sss_unterbrechen_vorher.sa_handler != SIG_IGN)
        {
            sss_unterbrechen_vorher.sa_handler(signal);
        }
        return;
    }
    greg_t* register_stand = ((ucontext_t*)kontext)->uc_mcontext.gregs;
    uint64_t rip = (uint64_t)register_stand[SSS_REG_RIP];
    if (!sss_unterbrechbar(a, rip)) return;
    a->unterbrochen_bei = rip;
    register_stand[SSS_REG_RIP] = (greg_t)(uintptr_t)sss_faser_unterbrochen_einstieg;
}
#endif
#endif

// Einmal, bevor der erste Arbeiterfaden läuft
static void
sss_unterbrechen_vorbereiten(void)
{
#if !defined(SSS_FASER_VM) && (defined(_WIN32) || defined(WIN32))
    DWORD platz = TlsAlloc();
    // Nur die ersten 64 liegen im TEB selbst
    if (platz < 64) sss_rt_fremd_versatz = 0x1480u + 8u * (uint32_t)platz;
#endif
#if SSS_FASER_SIGNALE
    uint32_t r[4] = {0};
    sss_cpuid(1, 0, r);
    if ((r[2] & (1u << 27)) == 0) return; // OSXSAVE
    uint32_t unten = 0;
    uint32_t oben = 0;
    __asm__ volatile("xgetbv" : "=a"(unten), "=d"(oben) : "c"(0));
    uint32_t maske = unten & SSS_XSAVE_TEILE;
    for (uint32_t i = 2; i < 8; ++i)
    {
        if ((maske & (1u << i)) == 0) continue;
        sss_cpuid(0xD, i, r);
        if (r[0] + r[1] > SSS_XSAVE_PLATZ) return;
    }
    sss_xsave_maske = maske;
#if !defined(_WIN32) && !defined(WIN32)
    struct sigaction behandlung = { .sa_sigaction = sss_unterbrechen_signal, .sa_flags = SA_SIGINFO | SA_ONSTACK | SA_RESTART };
    sigemptyset(&behandlung.sa_mask);
    sigaction(SSS_UNTERBRECHEN_SIGNAL, &behandlung, &sss_unterbrechen_vorher);
#endif
#endif
}

// Hält die Faser an, die auf `p` seit `lauf` rechnet, wenn sie gerade an einer erlaubten Stelle steht. Nur der Überwacher
static void
sss_platz_unterbrechen(sss_platz_t* p, uint64_t lauf)
{
    sss_arbeiter_t* a = p->arbeiter; // er hat den Platz, also gibt es ihn
#if SSS_FASER_SIGNALE
    if (sss_xsave_maske != 0 && __atomic_load_n(&sss_code_ende, __ATOMIC_ACQUIRE) != 0)
    {
#if defined(_WIN32) || defined(WIN32)
        if (a->faden == NULL || SuspendThread(a->faden) == (DWORD)-1) return;
        CONTEXT k;
        k.ContextFlags = CONTEXT_CONTROL;
        // Erst GetThreadContext wartet, bis er wirklich steht
        if (GetThreadContext(a->faden, &k) && __atomic_load_n(&p->lauf, __ATOMIC_ACQUIRE) == lauf && sss_unterbrechbar(a, k.Rip))
        {
            a->unterbrochen_bei = k.Rip;
            k.Rip = (DWORD64)(uintptr_t)sss_faser_unterbrochen_einstieg;
            SetThreadContext(a->faden, &k);
        }
        ResumeThread(a->faden);
#else
        (void)lauf;
        pthread_kill(a->faden, SSS_UNTERBRECHEN_SIGNAL);
#endif
        return;
    }
#endif
    (void)a;
    __atomic_store_n(&p->bitte, lauf, __ATOMIC_RELAXED);
    __atomic_store_n(&sss_rt_faser_bitte, 1, __ATOMIC_RELAXED);
}
// }}}

// Überwacher {{{
// Ein eigener Faden. Er greift nur ein, wenn kein Arbeiterfaden schläft, denn sonst findet der die Arbeit: Er stiehlt sie dem,
// der feststeckt oder rechnet, und wartet auf Fristen und Netz. Wer länger als SSS_FASER_ANTEIL rechnet, wird unterbrochen.
// Wer in zwei Runden hintereinander mit derselben Faser in C steckt, verliert seinen Platz. Ob es noch derselbe Aufruf ist,
// spielt keine Rolle; die Faser hat den Platz dann jedenfalls lange genug.

static void
sss_überwacher_schlafen(int64_t nanos, void* uhr)
{
#if defined(_WIN32) || defined(WIN32)
    LARGE_INTEGER bis = { .QuadPart = -(nanos / 100) };
    if (uhr != NULL && SetWaitableTimer((HANDLE)uhr, &bis, 0, NULL, NULL, FALSE))
    {
        WaitForSingleObject((HANDLE)uhr, INFINITE);
        return;
    }
    Sleep((DWORD)((nanos + 999999) / 1000000));
#else
    (void)uhr;
    struct timespec dauer = { .tv_sec = 0, .tv_nsec = (long)nanos };
    nanosleep(&dauer, NULL);
#endif
}

// Für so viele Plätze gäbe es Arbeit
static int64_t
sss_überwacher_bedarf(void)
{
    int64_t erg = sss_liste_anzahl(&sss_gemeinsam);
    for (int i = 0; i < sss_plätze_anzahl; ++i)
    {
        erg += sss_liste_anzahl(&sss_plätze[i].bereit);
    }
    // Auf die nächste Frist und auf das Netz muss jemand achten
    int wacht = sss_netz_bereit() || __atomic_load_n(&sss_nächste_frist, __ATOMIC_SEQ_CST) != SSS_FASER_NIE;
    return erg == 0 && wacht ? 1 : erg;
}

static sss_arbeiter_t*
sss_ersatz_holen(void)
{
    SSS_FASER_SPERREN(&sss_ersatz_sperre);
    sss_arbeiter_t* a = sss_ersatz;
    int starten = a == NULL && sss_arbeiter_anzahl < SSS_ARBEITER_HÖCHSTENS;
    if (a != NULL)
    {
        sss_ersatz = a->danach;
        sss_ersatz_anzahl -= 1;
    }
    SSS_FASER_ENTSPERREN(&sss_ersatz_sperre);
    if (!starten) return a;

    a = sss_arbeiter_starten(NULL);
    SSS_FASER_SPERREN(&sss_ersatz_sperre);
    if (a != NULL) sss_arbeiter_anzahl += 1;
    SSS_FASER_ENTSPERREN(&sss_ersatz_sperre);
    return a;
}

// Gibt den Platz von dem, der dort seit `lauf` dieselbe Faser ausführt, an einen anderen; 0: Es gibt keinen mehr
static int
sss_platz_umbesetzen(sss_platz_t* p, uint64_t lauf)
{
    sss_arbeiter_t* ersatz = sss_ersatz_holen();
    if (ersatz == NULL) return 0;

    // Zuerst das Zeichen: Danach kann der Faden schon enden. Kam die Faser gerade zurück, gibt sie einmal unnötig nach
    __atomic_store_n(&p->arbeiter->stand->ersetzt, 1, __ATOMIC_RELAXED);
    int gut = __atomic_compare_exchange_n(&p->lauf, &lauf, lauf + 1, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE);
    if (gut) p->arbeiter = ersatz;

    SSS_FASER_SPERREN(&sss_ersatz_sperre);
    if (gut)
    {
        ersatz->neu = 0; // sonst trüge er sich nach dem Verlust dieses Platzes nicht ein, und niemand fände ihn wieder
        __atomic_store_n(&ersatz->platz, p, __ATOMIC_RELEASE);
        sss_bedingung_wecken(&ersatz->weckruf);
    }
    else
    {
        ersatz->danach = sss_ersatz;
        sss_ersatz = ersatz;
        sss_ersatz_anzahl += 1;
    }
    SSS_FASER_ENTSPERREN(&sss_ersatz_sperre);
    return 1;
}

static void
sss_überwacher_laufen(void)
{
    void* uhr = NULL;
#if defined(_WIN32) || defined(WIN32)
    // Sleep wacht nur etwa alle 16 ms auf
#if !defined(CREATE_WAITABLE_TIMER_HIGH_RESOLUTION)
#define CREATE_WAITABLE_TIMER_HIGH_RESOLUTION 0x00000002
#endif
    // Rechnen alle Kerne, müsste er sonst selbst auf einen warten. Er schläft fast immer
    SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_HIGHEST);
    uhr = CreateWaitableTimerExW(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
#endif
    int64_t abstand = SSS_ÜBERWACHER_KURZ;
    int ruhig = 0;
    for (;;)
    {
        sss_überwacher_schlafen(SSS_FASER_IMMER && abstand > SSS_FASER_ANTEIL ? SSS_FASER_ANTEIL : abstand, uhr);
        abstand = abstand * 2 > SSS_ÜBERWACHER_LANG ? SSS_ÜBERWACHER_LANG : abstand * 2;

        __atomic_store_n(&sss_rt_faser_bitte, 0, __ATOMIC_RELAXED);
        if (!SSS_FASER_IMMER && __atomic_load_n(&sss_schläfer_anzahl, __ATOMIC_SEQ_CST) > 0)
        {
            ruhig += 1;
            if (ruhig < SSS_ÜBERWACHER_RUHE) continue;
            SSS_FASER_SPERREN(&sss_schlaf_sperre);
            sss_überwacher_ruht = sss_schläfer_anzahl > 0;
            while (sss_überwacher_ruht)
            {
                sss_bedingung_warten(&sss_überwacher_weckruf, &sss_schlaf_sperre, SSS_FASER_NIE);
            }
            SSS_FASER_ENTSPERREN(&sss_schlaf_sperre);
            abstand = SSS_ÜBERWACHER_KURZ;
            ruhig = 0;
            continue;
        }
        ruhig = 0;
        int64_t bedarf = sss_überwacher_bedarf();
        int64_t jetzt = sss_faser_jetzt();
        for (int i = 0; i < sss_plätze_anzahl; ++i)
        {
            sss_platz_t* p = &sss_plätze[i];
            uint64_t lauf = __atomic_load_n(&p->lauf, __ATOMIC_ACQUIRE);
            // Wer einen Platz hat, endet nicht, und nehmen kann ihn nur der Überwacher. `stand` gilt also noch
            sss_fremd_stand_t* stand = p->arbeiter != NULL ? __atomic_load_n(&p->arbeiter->stand, __ATOMIC_ACQUIRE) : NULL;
            int in_c = lauf % 2 != 0 && stand != NULL && __atomic_load_n(&stand->in_c, __ATOMIC_RELAXED) != 0;
            int fest = in_c && p->gesehen == lauf;
            p->gesehen = in_c ? lauf : 0;
            if (p->rechnet != lauf)
            {
                p->rechnet = lauf;
                p->seit = jetzt;
                p->gebeten = 0;
            }
            if (lauf % 2 != 0 && !in_c && stand != NULL && jetzt - p->seit >= SSS_FASER_ANTEIL && (bedarf > 0 || SSS_FASER_IMMER))
            {
                sss_platz_unterbrechen(p, lauf);
                // Er war vielleicht gerade in der Laufzeit; beim ersten Mal gleich noch einmal nachsehen
                if (!p->gebeten) abstand = SSS_ÜBERWACHER_KURZ;
                p->gebeten = 1;
                if (!SSS_FASER_IMMER) bedarf -= 1;
                continue;
            }
            if (!fest || bedarf <= 0) continue;
            if (!sss_platz_umbesetzen(p, lauf)) break;
            p->gesehen = 0;
            bedarf -= 1;
            abstand = SSS_ÜBERWACHER_KURZ;
        }
    }
}

#if defined(_WIN32) || defined(WIN32)
static unsigned __stdcall
sss_überwacher_einstieg(void* ungenutzt)
{
    (void)ungenutzt;
    sss_überwacher_laufen();
    return 0;
}
#else
static void*
sss_überwacher_einstieg(void* ungenutzt)
{
    (void)ungenutzt;
    sss_überwacher_laufen();
    return NULL;
}
#endif
// }}}

// Anlaufen und Dienste {{{

// So viele Kerne darf der Prozess benutzen; mehr Arbeiterfäden nähmen einander nur die Zeit weg. Gegenstücke:
// `bis_bs_cpu_kerne` (q/bis) und `ProzessorAnzahl` (d/std/parallel.sss)
static int64_t
sss_kerne(void)
{
    int64_t erg = 0;
#if defined(_WIN32) || defined(WIN32)
    DWORD_PTR erlaubt = 0;
    DWORD_PTR alle = 0;
    // Nur eine Einschränkung zählt: Ohne sie nennt Windows bei mehr als 64 Kernen bloß die einer Gruppe oder 0
    if (GetProcessAffinityMask(GetCurrentProcess(), &erlaubt, &alle) && erlaubt != alle)
    {
        erg = __builtin_popcountll((unsigned long long)erlaubt);
    }
    if (erg == 0) erg = (int64_t)GetActiveProcessorCount(ALL_PROCESSOR_GROUPS);
#else
#if defined(__linux__)
    // sched_getaffinity selbst gibt es nur mit _GNU_SOURCE. Neue Fäden erben, was für den rufenden gilt
    unsigned long long erlaubt[128] = {0}; // 8192 Kerne, mehr kennt Linux nicht
    long bytes = syscall(SYS_sched_getaffinity, 0, sizeof(erlaubt), erlaubt);
    for (size_t i = 0; bytes > 0 && i < sizeof(erlaubt) / sizeof(erlaubt[0]); ++i) erg += __builtin_popcountll(erlaubt[i]);
#endif
    if (erg == 0) erg = (int64_t)sysconf(_SC_NPROCESSORS_ONLN);
#endif
    return erg < 1 ? 1 : erg;
}

// Startet beim ersten Mal die Arbeiterfäden; 0, wenn nicht einer davon läuft
static int
sss_arbeiter_bereitstellen(void)
{
    if (__atomic_load_n(&sss_plätze, __ATOMIC_ACQUIRE) != NULL) return 1;

    SSS_FASER_SPERREN(&sss_anlegen_sperre);
    if (sss_plätze == NULL)
    {
        int64_t kerne = sss_kerne();
        size_t größe = (size_t)kerne * sizeof(sss_platz_t);
#if defined(_WIN32) || defined(WIN32)
        sss_platz_t* alle = (sss_platz_t*)_aligned_malloc(größe, _Alignof(sss_platz_t));
#else
        sss_platz_t* alle = (sss_platz_t*)aligned_alloc(_Alignof(sss_platz_t), größe);
#endif
        if (alle != NULL)
        {
            memset(alle, 0, größe);
#if defined(_WIN32) || defined(WIN32)
            // Hinten: ASan belegt seinen Schattenspeicher in einer eigenen Ausnahmebehandlung, und die muss zuerst kommen
            AddVectoredExceptionHandler(0, sss_faser_ausnahme);
#else
            struct sigaction behandlung = { .sa_sigaction = sss_faser_signal, .sa_flags = SA_SIGINFO | SA_ONSTACK };
            sigemptyset(&behandlung.sa_mask);
            sigaction(SIGSEGV, &behandlung, &sss_signal_vorher);
#endif
            sss_unterbrechen_vorbereiten();
            for (int64_t i = 0; i < kerne; ++i)
            {
                alle[i].zufall = (uint32_t)i * 2654435761u + 1u;
                sss_bedingung_init(&alle[i].weckruf);
#if !defined(_WIN32) && !defined(WIN32)
                pthread_mutex_init(&alle[i].sperre, NULL);
#endif
            }
            // Die Zahl steht fest, bevor der erste läuft: Er geht beim Suchen alle durch. Ein Platz ohne Faden schadet nicht
            sss_plätze_anzahl = (int)kerne;
            __atomic_store_n(&sss_plätze, alle, __ATOMIC_RELEASE);
            int64_t laufend = 0;
            for (int64_t i = 0; i < kerne; ++i)
            {
                laufend += sss_arbeiter_starten(&alle[i]) != NULL;
            }
            if (laufend == 0) sss_faden_panik("Für Fasern ließ sich kein Arbeiterfaden starten");
            sss_arbeiter_anzahl = laufend; // vor dem Überwacher zählt niemand mit
            sss_bedingung_init(&sss_überwacher_weckruf);
            // Ohne ihn hält ein Aufruf in C seinen Platz auf, sonst fehlt nichts
            (void)sss_hilfsfaden_starten(sss_überwacher_einstieg, NULL);
        }
    }
    SSS_FASER_ENTSPERREN(&sss_anlegen_sperre);
    return sss_plätze != NULL;
}

// Legt beim ersten Mal den Anschluss an. Auch wenn nur Fäden warten, holen die Arbeiterfäden die Meldungen ab
static int
sss_netz_bereitstellen(void)
{
    if (sss_netz_bereit()) return 1;
    if (!SSS_NETZ || !SSS_FASER_WECHSEL || !sss_arbeiter_bereitstellen()) return 0;

    SSS_FASER_SPERREN(&sss_anlegen_sperre);
    if (!sss_netz_bereit() && sss_netz_anschluss_anlegen()) __atomic_store_n(&sss_netz_an, 1, __ATOMIC_SEQ_CST);
    SSS_FASER_ENTSPERREN(&sss_anlegen_sperre);
    if (!sss_netz_bereit()) return 0;
    sss_arbeiter_wecken(); // einer von denen, die schon schlafen, muss an den Anschluss
    return 1;
}

static int64_t
sss_faser_dienst(int64_t welcher, int64_t argument)
{
    sss_netzpunkt_t* p = (sss_netzpunkt_t*)(intptr_t)argument;
    switch (welcher)
    {
        case SSS_FASER_DIENST_IN_FASER:      return sss_faser_diese() != NULL;
#if !defined(SSS_FASER_VM)
        case SSS_FASER_DIENST_ZUSAMMENHALTEN:
        {
            sss_faser_t* f = sss_faser_diese();
            if (f != NULL) f->zusammengehalten += 1;
            return 0;
        }
        case SSS_FASER_DIENST_LOSLASSEN:
        {
            sss_faser_t* f = sss_faser_diese();
            if (f == NULL) return 0;
            if (f->zusammengehalten == 0) sss_faden_panik(SSS_FASER_MELDUNG_FREIGEBEN);
            f->zusammengehalten -= 1;
            if (__atomic_load_n(&sss_fremd_stand_dieser()->ersetzt, __ATOMIC_RELAXED) != 0) sss_faser_aus_c();
            return 0;
        }
#endif
        case SSS_FASER_DIENST_PUNKT_NEHMEN:  return sss_netz_bereitstellen() ? (int64_t)(intptr_t)sss_netzpunkt_nehmen() : 0;
        case SSS_FASER_DIENST_PUNKT_ABGEBEN: sss_netzpunkt_abgeben(p); return 0;
        case SSS_FASER_DIENST_ANMELDEN:      return sss_netz_bereitstellen() ? sss_netz_anmelden(argument) : -1;
#if defined(_WIN32) || defined(WIN32)
        case SSS_FASER_DIENST_EREIGNIS:      return sss_netz_ereignis(p);
        case SSS_FASER_DIENST_BEOBACHTEN:    SetThreadpoolWait(p->beobachter, p->ereignis, NULL); return 0;
#elif SSS_NETZ
        case SSS_FASER_DIENST_ABMELDEN:
            return epoll_ctl(sss_netz_anschluss, EPOLL_CTL_DEL, (int)p->sockel, NULL) == 0 ? 0 : errno;
#endif
        default: return 0;
    }
}
// }}}

#if !defined(SSS_FASER_VM)
// Startet `routine(daten)` in einer neuen Faser mit einer Kopie der umgebung; 0, wenn das nicht geht
int64_t
sss_rt_faser_starten(void* routine, void* daten, uint64_t stapel_größe, const void* umgebung)
{
    if (routine == NULL) sss_faden_panik("Faser mit leerem Routinenwert gestartet");
    if (stapel_größe > (uint64_t)INT32_MAX) return 0;
    uint64_t arena = sss_rt_ausrichten(stapel_größe < 4096 ? 4096 : stapel_größe, 4096);
    uint64_t system = arena + (arena < SSS_FASER_SYSTEM_MIN ? SSS_FASER_SYSTEM_MIN : arena);
    if (!sss_arbeiter_bereitstellen()) return 0;

    sss_faser_t* f = sss_faser_holen(arena, system);
    if (f == NULL) return 0;
    f->routine = routine;
    f->daten = daten;
    f->zusammengehalten = 0;
    f->am_faden = 0;
    memcpy(f->umgebung, umgebung, (size_t)sss_umgebung_größe);
    uint32_t index = sss_faden_index_neu();
    memcpy(f->umgebung, &index, sizeof(index));
    uint64_t zugesagt = f->zustand.arena_zugesagt; // bleibt beim Wiederverwenden
    memset(&f->zustand, 0, sizeof(f->zustand));
    f->zustand.arena = f->arena;
    f->zustand.arena_kap = arena;
#if defined(_WIN32) || defined(WIN32)
    f->zustand.arena_zugesagt = zugesagt;
#else
    (void)zugesagt;
    f->zustand.arena_zugesagt = arena;
#endif
    f->zustand.sp = 16;
    f->zustand.umgebung = f->umgebung;

    __atomic_fetch_add(&sss_fasern_lebend, 1, __ATOMIC_ACQ_REL);
    sss_fasern_bereit(f, f, 1, 0);
    return 1;
}

// Lässt andere Fasern an die Reihe; in einem Faden ohne Wirkung
void
sss_rt_faser_nachgeben(void)
{
    sss_faser_t* f = sss_faser_diese();
    if (f != NULL && f->zusammengehalten == 0) sss_faser_anhalten(f, SSS_FASER_GIBT_NACH);
}

// Um jeden Aufruf in C, in Programmen mit Fasern: So bemerkt der Überwacher, wer dort feststeckt. Das Backend x64 schreibt
// dasselbe als Befehle in den Code
void
sss_rt_fremd_anfang(void)
{
    __atomic_store_n(&sss_fremd_stand_dieser()->in_c, 1, __ATOMIC_RELAXED);
}

void
sss_rt_fremd_ende(void)
{
    sss_fremd_stand_t* stand = sss_fremd_stand_dieser();
    __atomic_store_n(&stand->in_c, 0, __ATOMIC_RELAXED);
    if (__atomic_load_n(&stand->ersetzt, __ATOMIC_RELAXED) != 0) sss_faser_aus_c();
}

// Am Ende jedes Einstiegs aus C, auch eines Exports, in Programmen mit Fasern
void
sss_rt_callback_verlassen(void)
{
    sss_faser_am_faden(-1);
    sss_rt_fremd_anfang();
}

int64_t
sss_rt_faser_dienst(int64_t welcher, int64_t argument)
{
    return sss_faser_dienst(welcher, argument);
}
#endif

#endif
#endif
