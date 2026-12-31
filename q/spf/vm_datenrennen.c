// Prüfung auf Datenrennen in der VM (k/parallel-programming.md Abschnitt 6.2), eingebunden von vm_faden.c.
//
// Zwei Zugriffe auf dieselben Bytes sind ein Rennen, wenn mindestens einer schreibt, nicht beide atomar sind und keine
// Synchronisation sie ordnet. Die Ordnung verfolgen Vektoruhren: Jeder Faden zählt seine Abschnitte und kennt den
// Stand aller anderen, soweit er über Start, Warten, Sperren und atomare Operationen davon erfahren hat. Je acht
// Bytes Speicher merkt sich ein Schatten die letzten vier Zugriffe; ein älterer kann dabei verloren gehen, ein
// gemeldetes Rennen ist aber immer eines.
//
// Eine einzige Sperre schützt alles hier. Sie wird höchstens unter `lauf->sperre` genommen, nie umgekehrt.
// Der Speicher kommt vom Betriebssystem, denn aufgegebene Fäden rufen noch an.

#define RENNEN_SEITE       4096ULL
#define RENNEN_ZELLEN      4
#define RENNEN_BLOCK       (1024ULL * 1024ULL)
#define RENNEN_MELDUNGEN   20

enum { RENNEN_SCHREIBT = 1, RENNEN_ATOMAR = 2 };

typedef struct RENNEN_zelle_t
{
    n32 zeit;
    n32 faden; // Kennung + 1; 0: leer
    g32 pc;    // Befehl des Zugriffs
    n8 maske;  // welche der acht Bytes
    n8 art;
} RENNEN_zelle_t;

typedef struct RENNEN_schatten_t
{
    RENNEN_zelle_t zellen[RENNEN_SEITE / 8][RENNEN_ZELLEN];
} RENNEN_schatten_t;

typedef struct RENNEN_uhr_t
{
    n32* stände; // Index: Kennung des Fadens
    n64 anzahl;
} RENNEN_uhr_t;

// Sperre, atomare Variable oder anderes, worüber Fäden sich ordnen
typedef struct RENNEN_treffpunkt_t
{
    RENNEN_uhr_t schreiber;
    RENNEN_uhr_t leser; // nur Lese-Schreib-Sperren: Leser ordnen sich nicht untereinander
    w32 exklusiv;
} RENNEN_treffpunkt_t;

typedef struct RENNEN_verzeichnis_t
{
    n64* schlüssel; // 0: frei
    void** werte;
    n64 platz;      // Zweierpotenz
    n64 anzahl;
} RENNEN_verzeichnis_t;

typedef struct RENNEN_stück_t RENNEN_stück_t;
struct RENNEN_stück_t
{
    RENNEN_stück_t* vorher;
    n64 belegt;
};

typedef struct SPF_vm_rennen_t
{
    BIS_sperre_t sperre;
    const SPF_vm_programm_t* prog;
    FILE* ausgabe;
    RENNEN_stück_t* stück;
    RENNEN_verzeichnis_t seiten;      // Seitennummer -> RENNEN_schatten_t
    RENNEN_verzeichnis_t treffpunkte; // Adresse oder Kennung -> RENNEN_treffpunkt_t
    RENNEN_uhr_t* uhren;              // Index: Kennung des Fadens
    n64 uhren_platz;
    n64 verdrängen; // reihum
    w32 mehrere;    // ab dem ersten gestarteten Faden; vorher kann nichts rennen
    w32 kein_speicher;
    n64 anzahl;
    SPF_ir_ort_t gemeldet[RENNEN_MELDUNGEN][2];
} SPF_vm_rennen_t;

static void*
rennen_anfordern(SPF_vm_rennen_t* r, n64 größe)
{
    größe = vm_ausrichten(größe, 16);
    n64 kopf = vm_ausrichten(sizeof(RENNEN_stück_t), 16);
    if (r->stück == NULL || r->stück->belegt + größe > RENNEN_BLOCK)
    {
        n64 gesamt = kopf + größe > RENNEN_BLOCK ? kopf + größe : RENNEN_BLOCK;
        RENNEN_stück_t* neu = (RENNEN_stück_t*)vm_lauf_anfordern(gesamt);
        if (neu == NULL)
        {
            r->kein_speicher = true;
            return NULL;
        }
        neu->vorher = r->stück;
        neu->belegt = kopf;
        r->stück = neu;
    }
    void* erg = (n8*)r->stück + r->stück->belegt;
    r->stück->belegt += größe;
    return erg;
}

static n64
rennen_stelle(const RENNEN_verzeichnis_t* v, n64 schlüssel)
{
    n64 i = (schlüssel * 0x9E3779B97F4A7C15ULL) >> 20;
    while (v->schlüssel[i & (v->platz - 1)] != 0 && v->schlüssel[i & (v->platz - 1)] != schlüssel)
    {
        i += 1;
    }
    return i & (v->platz - 1);
}

static void*
rennen_nachschlagen(const RENNEN_verzeichnis_t* v, n64 schlüssel)
{
    return v->platz > 0 ? v->werte[rennen_stelle(v, schlüssel)] : NULL;
}

// Der Eintrag zu `schlüssel`, notfalls ein genullter der Größe `größe`; NULL: kein Speicher
static void*
rennen_eintrag(SPF_vm_rennen_t* r, RENNEN_verzeichnis_t* v, n64 schlüssel, n64 größe)
{
    void* erg = rennen_nachschlagen(v, schlüssel);
    if (erg != NULL)
    {
        return erg;
    }
    if ((v->anzahl + 1) * 2 > v->platz)
    {
        RENNEN_verzeichnis_t neu = { .platz = v->platz > 0 ? v->platz * 2 : 1024, .anzahl = v->anzahl };
        neu.schlüssel = (n64*)rennen_anfordern(r, neu.platz * sizeof(n64));
        neu.werte = (void**)rennen_anfordern(r, neu.platz * sizeof(void*));
        if (neu.schlüssel == NULL || neu.werte == NULL)
        {
            return NULL;
        }
        for (n64 i = 0; i < v->platz; ++i)
        {
            if (v->schlüssel[i] != 0)
            {
                n64 stelle = rennen_stelle(&neu, v->schlüssel[i]);
                neu.schlüssel[stelle] = v->schlüssel[i];
                neu.werte[stelle] = v->werte[i];
            }
        }
        *v = neu;
    }
    erg = rennen_anfordern(r, größe);
    if (erg != NULL)
    {
        n64 stelle = rennen_stelle(v, schlüssel);
        v->schlüssel[stelle] = schlüssel;
        v->werte[stelle] = erg;
        v->anzahl += 1;
    }
    return erg;
}

static w32
rennen_uhr_platz(SPF_vm_rennen_t* r, RENNEN_uhr_t* uhr, n64 anzahl)
{
    if (anzahl > uhr->anzahl)
    {
        // Immer eine Zweierpotenz: Uhren übernehmen den Platz voneinander und schaukelten sich sonst hoch
        n64 platz = 8;
        while (platz < anzahl)
        {
            platz *= 2;
        }
        n32* neu = (n32*)rennen_anfordern(r, platz * sizeof(n32));
        if (neu == NULL)
        {
            return false;
        }
        if (uhr->anzahl > 0)
        {
            memcpy(neu, uhr->stände, (size_t)uhr->anzahl * sizeof(n32));
        }
        uhr->stände = neu;
        uhr->anzahl = platz;
    }
    return true;
}

// `ziel` weiß danach auch alles, was `quelle` weiß
static void
rennen_uhr_verbinden(SPF_vm_rennen_t* r, RENNEN_uhr_t* ziel, const RENNEN_uhr_t* quelle)
{
    if (!rennen_uhr_platz(r, ziel, quelle->anzahl))
    {
        return;
    }
    for (n64 i = 0; i < quelle->anzahl; ++i)
    {
        if (quelle->stände[i] > ziel->stände[i])
        {
            ziel->stände[i] = quelle->stände[i];
        }
    }
}

// Die Uhr eines Fadens; NULL: kein Speicher
static RENNEN_uhr_t*
rennen_uhr(SPF_vm_rennen_t* r, n64 kennung)
{
    if (kennung >= r->uhren_platz)
    {
        n64 platz = r->uhren_platz > 0 ? r->uhren_platz * 2 : 16;
        platz = platz <= kennung ? kennung + 1 : platz;
        RENNEN_uhr_t* neu = (RENNEN_uhr_t*)rennen_anfordern(r, platz * sizeof(RENNEN_uhr_t));
        if (neu == NULL)
        {
            return NULL;
        }
        if (r->uhren_platz > 0)
        {
            memcpy(neu, r->uhren, (size_t)r->uhren_platz * sizeof(RENNEN_uhr_t));
        }
        r->uhren = neu;
        r->uhren_platz = platz;
    }
    RENNEN_uhr_t* uhr = &r->uhren[kennung];
    if (!rennen_uhr_platz(r, uhr, kennung + 1))
    {
        return NULL;
    }
    if (uhr->stände[kennung] == 0)
    {
        uhr->stände[kennung] = 1;
    }
    return uhr;
}

static SPF_vm_rennen_t*
vm_rennen_erstellen(const SPF_vm_programm_t* prog, FILE* ausgabe)
{
    SPF_vm_rennen_t* r = (SPF_vm_rennen_t*)vm_lauf_anfordern(sizeof(SPF_vm_rennen_t));
    if (r != NULL)
    {
        r->prog = prog;
        r->ausgabe = ausgabe;
        bis_bs_sperre_init(&r->sperre);
    }
    return r;
}

static void
vm_rennen_freigeben(SPF_vm_rennen_t* r)
{
    if (r == NULL)
    {
        return;
    }
    while (r->stück != NULL)
    {
        RENNEN_stück_t* vorher = r->stück->vorher;
        bis_betriebssystem_speicher_freigeben(r->stück);
        r->stück = vorher;
    }
    bis_bs_sperre_zerstören(&r->sperre);
    bis_betriebssystem_speicher_freigeben(r);
}

static void
rennen_seite_ausgeben(SPF_vm_rennen_t* r, const char* anfang, n64 kennung, n8 art, g32 pc)
{
    fprintf(r->ausgabe, "  %s ", anfang);
    if (kennung == 0)
    {
        fprintf(r->ausgabe, "der Hauptfaden ");
    }
    else
    {
        fprintf(r->ausgabe, "Faden %llu ", (unsigned long long)kennung);
    }
    fprintf(r->ausgabe, "%s%s", (art & RENNEN_SCHREIBT) != 0 ? "schreibt" : "liest",
        (art & RENNEN_ATOMAR) != 0 ? " (atomar)" : "");
    SPF_backend_stelle_t stelle = vm_stelle_befehl(r->prog, pc);
    if (stelle.zeile > 0)
    {
        fprintf(r->ausgabe, " bei %.*s:%d:%d", (int)stelle.datei.größe, stelle.datei.daten, stelle.zeile, stelle.spalte);
    }
    fprintf(r->ausgabe, "\n");
}

static SPF_ir_ort_t
rennen_ort(const SPF_vm_rennen_t* r, g32 pc)
{
    return r->prog->modul != NULL && (n64)pc < bis_sf_anzahl(&r->prog->orte) ? bis_sf_wert(&r->prog->orte, (n64)pc)
                                                                            : (SPF_ir_ort_t){0};
}

static w32
rennen_ort_gleich(SPF_ir_ort_t a, SPF_ir_ort_t b)
{
    return a.quelle == b.quelle && a.versatz == b.versatz;
}

// Meldet ein Rennen einmal je Paar von Quellstellen: `x += 1` liest und schreibt, ist aber ein Fehler
static void
rennen_melden(SPF_vm_rennen_t* r, const RENNEN_zelle_t* früher, n64 kennung, n8 art, g32 pc)
{
    SPF_ir_ort_t hier = rennen_ort(r, pc);
    SPF_ir_ort_t davor = rennen_ort(r, früher->pc);
    n64 bekannt = r->anzahl < RENNEN_MELDUNGEN ? r->anzahl : RENNEN_MELDUNGEN;
    for (n64 i = 0; i < bekannt; ++i)
    {
        SPF_ir_ort_t* paar = r->gemeldet[i];
        if ((rennen_ort_gleich(paar[0], davor) && rennen_ort_gleich(paar[1], hier)) ||
            (rennen_ort_gleich(paar[0], hier) && rennen_ort_gleich(paar[1], davor)))
        {
            return;
        }
    }
    if (r->anzahl >= RENNEN_MELDUNGEN)
    {
        return;
    }
    r->gemeldet[r->anzahl][0] = davor;
    r->gemeldet[r->anzahl][1] = hier;
    r->anzahl += 1;

    fflush(stdout);
    fprintf(r->ausgabe, "Datenrennen: Zwei Fäden greifen ohne Ordnung auf denselben Speicher zu.\n");
    rennen_seite_ausgeben(r, "Hier: ", kennung, art, pc);
    rennen_seite_ausgeben(r, "Davor:", (n64)früher->faden - 1, früher->art, früher->pc);
    if (r->anzahl == RENNEN_MELDUNGEN)
    {
        fprintf(r->ausgabe, "Weitere Datenrennen werden nicht mehr gemeldet.\n");
    }
    fflush(r->ausgabe);
}

// Unter `sperre`
static void
rennen_zugriff(SPF_vm_rennen_t* r, n64 kennung, n64 adr, n64 größe, n8 art, g32 pc)
{
    RENNEN_uhr_t* uhr = rennen_uhr(r, kennung);
    if (uhr == NULL)
    {
        return;
    }
    n64 ende = adr + größe;
    RENNEN_schatten_t* schatten = NULL;
    n64 seite = 0;
    for (n64 korn = adr & ~7ULL; korn < ende; korn += 8)
    {
        if (schatten == NULL || korn / RENNEN_SEITE != seite)
        {
            seite = korn / RENNEN_SEITE;
            schatten = (RENNEN_schatten_t*)rennen_eintrag(r, &r->seiten, seite, sizeof(RENNEN_schatten_t));
            if (schatten == NULL)
            {
                return;
            }
        }
        n8 maske = 0xFF;
        if (korn < adr) maske = (n8)(maske & (0xFF << (adr - korn)));
        if (korn + 8 > ende) maske = (n8)(maske & (0xFF >> (korn + 8 - ende)));

        RENNEN_zelle_t* zellen = schatten->zellen[(korn % RENNEN_SEITE) / 8];
        RENNEN_zelle_t* ziel = NULL;
        for (g32 i = 0; i < RENNEN_ZELLEN; ++i)
        {
            RENNEN_zelle_t* z = &zellen[i];
            if (z->faden == 0)
            {
                ziel = ziel != NULL ? ziel : z;
                continue;
            }
            n64 anderer = (n64)z->faden - 1;
            w32 davor = anderer == kennung || (anderer < uhr->anzahl && z->zeit <= uhr->stände[anderer]);
            if (davor)
            {
                // Der neue Zugriff ersetzt ihn, wenn er mindestens so viele spätere Rennen aufdeckt
                w32 schreibt = (art & RENNEN_SCHREIBT) != 0 || (z->art & RENNEN_SCHREIBT) == 0;
                w32 atomar = (art & RENNEN_ATOMAR) == 0 || (z->art & RENNEN_ATOMAR) != 0;
                if ((z->maske & ~maske) == 0 && schreibt && atomar)
                {
                    if (ziel != NULL && ziel->faden != 0)
                    {
                        z->faden = 0;
                    }
                    else
                    {
                        ziel = z;
                    }
                }
            }
            else if ((z->maske & maske) != 0 && ((z->art | art) & RENNEN_SCHREIBT) != 0 &&
                     (z->art & art & RENNEN_ATOMAR) == 0)
            {
                rennen_melden(r, z, kennung, art, pc);
            }
        }
        if (ziel == NULL)
        {
            ziel = &zellen[r->verdrängen++ % RENNEN_ZELLEN];
        }
        *ziel = (RENNEN_zelle_t){
            .zeit = uhr->stände[kennung], .faden = (n32)kennung + 1, .pc = pc, .maske = maske, .art = art };
    }
}

static w32
rennen_prüft(const SPF_vm_rennen_t* r)
{
    return r != NULL && __atomic_load_n(&r->mehrere, __ATOMIC_ACQUIRE);
}

static void
vm_rennen_zugriff(SPF_vm_rennen_t* r, n64 kennung, n64 adr, n64 größe, n8 art, g32 pc)
{
    // Kein wirklicher Zugriff: der Befehl selbst meldet den Fehler
    if (größe == 0 || adr < SPF_VM_NULLSEITE || adr + größe < adr)
    {
        return;
    }
    bis_bs_sperre_sperren(&r->sperre);
    if (!r->kein_speicher)
    {
        rennen_zugriff(r, kennung, adr, größe, art, pc);
    }
    bis_bs_sperre_entsperren(&r->sperre);
}

// Der Speicher gehört ab jetzt etwas Neuem: Frühere Zugriffe zählen nicht mehr
static void
vm_rennen_vergessen(SPF_vm_rennen_t* r, n64 adr, n64 größe)
{
    if (!rennen_prüft(r) || größe == 0)
    {
        return;
    }
    n64 ende = vm_ausrichten(adr + größe, 8);
    bis_bs_sperre_sperren(&r->sperre);
    for (n64 a = adr & ~7ULL; a < ende;)
    {
        n64 seitenende = (a / RENNEN_SEITE + 1) * RENNEN_SEITE;
        n64 bis = seitenende < ende ? seitenende : ende;
        RENNEN_schatten_t* schatten = (RENNEN_schatten_t*)rennen_nachschlagen(&r->seiten, a / RENNEN_SEITE);
        if (schatten != NULL)
        {
            memset(schatten->zellen[(a % RENNEN_SEITE) / 8], 0, (size_t)((bis - a) / 8) * sizeof(schatten->zellen[0]));
        }
        a = bis;
    }
    bis_bs_sperre_entsperren(&r->sperre);
}

static void
rennen_weiterzählen(RENNEN_uhr_t* uhr, n64 kennung)
{
    uhr->stände[kennung] += 1;
}

// Der neue Faden kennt alles, was bisher im startenden geschah
static void
vm_rennen_starten(SPF_vm_rennen_t* r, n64 starter, n64 neu)
{
    if (r == NULL)
    {
        return;
    }
    bis_bs_sperre_sperren(&r->sperre);
    __atomic_store_n(&r->mehrere, true, __ATOMIC_RELEASE);
    RENNEN_uhr_t* ziel = rennen_uhr(r, neu);
    RENNEN_uhr_t* quelle = rennen_uhr(r, starter); // kann `uhren` umziehen
    ziel = ziel != NULL ? rennen_uhr(r, neu) : NULL;
    if (ziel != NULL && quelle != NULL)
    {
        rennen_uhr_verbinden(r, ziel, quelle);
        rennen_weiterzählen(quelle, starter);
    }
    bis_bs_sperre_entsperren(&r->sperre);
}

static void
vm_rennen_warten(SPF_vm_rennen_t* r, n64 wartender, n64 beendeter)
{
    if (r == NULL)
    {
        return;
    }
    bis_bs_sperre_sperren(&r->sperre);
    RENNEN_uhr_t* ziel = rennen_uhr(r, wartender);
    if (ziel != NULL && beendeter < r->uhren_platz)
    {
        rennen_uhr_verbinden(r, ziel, &r->uhren[beendeter]);
    }
    bis_bs_sperre_entsperren(&r->sperre);
}

typedef enum RENNEN_ereignis_e
{
    RENNEN_SPERREN,
    RENNEN_ENTSPERREN,
    RENNEN_LESEN_SPERREN,
    RENNEN_LESEN_ENTSPERREN,
    RENNEN_BEIDES_ENTSPERREN, // pthread_rwlock_unlock sagt nicht, was gesperrt war
} RENNEN_ereignis_e;

// Unter `sperre`
static void
rennen_treffen(SPF_vm_rennen_t* r, n64 kennung, n64 schlüssel, RENNEN_ereignis_e ereignis)
{
    RENNEN_uhr_t* uhr = rennen_uhr(r, kennung);
    RENNEN_treffpunkt_t* t = schlüssel == 0 || uhr == NULL ? NULL
        : (RENNEN_treffpunkt_t*)rennen_eintrag(r, &r->treffpunkte, schlüssel, sizeof(RENNEN_treffpunkt_t));
    if (t == NULL)
    {
        return;
    }
    if (ereignis == RENNEN_BEIDES_ENTSPERREN)
    {
        ereignis = t->exklusiv ? RENNEN_ENTSPERREN : RENNEN_LESEN_ENTSPERREN;
    }
    switch (ereignis)
    {
        case RENNEN_SPERREN:
            t->exklusiv = true;
            rennen_uhr_verbinden(r, uhr, &t->leser);
            rennen_uhr_verbinden(r, uhr, &t->schreiber);
            break;
        case RENNEN_LESEN_SPERREN:
            rennen_uhr_verbinden(r, uhr, &t->schreiber);
            break;
        case RENNEN_ENTSPERREN:
            t->exklusiv = false;
            rennen_uhr_verbinden(r, &t->schreiber, uhr);
            rennen_weiterzählen(uhr, kennung);
            break;
        default:
            rennen_uhr_verbinden(r, &t->leser, uhr);
            rennen_weiterzählen(uhr, kennung);
            break;
    }
}

static void
vm_rennen_treffen(SPF_vm_rennen_t* r, n64 kennung, n64 schlüssel, RENNEN_ereignis_e ereignis)
{
    bis_bs_sperre_sperren(&r->sperre);
    rennen_treffen(r, kennung, schlüssel, ereignis);
    bis_bs_sperre_entsperren(&r->sperre);
}

// --- Funktionen des Betriebssystems, die Fäden ordnen oder Speicher neu vergeben -----------------------------------

typedef enum RENNEN_erfolg_e
{
    RENNEN_IMMER,
    RENNEN_NICHT_NULL,
    RENNEN_NULL,
} RENNEN_erfolg_e;

typedef struct RENNEN_funktion_t
{
    const char* name;
    n8 stelle;       // Argument mit der Sperre
    g8 vorher;       // RENNEN_ereignis_e vor dem Aufruf, -1: keines
    g8 nachher;      // nach einem gelungenen Aufruf
    n8 erfolg;       // RENNEN_erfolg_e
} RENNEN_funktion_t;

static const RENNEN_funktion_t rennen_funktionen[] = {
    { "AcquireSRWLockExclusive", 0, -1, RENNEN_SPERREN, RENNEN_IMMER },
    { "ReleaseSRWLockExclusive", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "TryAcquireSRWLockExclusive", 0, -1, RENNEN_SPERREN, RENNEN_NICHT_NULL },
    { "AcquireSRWLockShared", 0, -1, RENNEN_LESEN_SPERREN, RENNEN_IMMER },
    { "ReleaseSRWLockShared", 0, RENNEN_LESEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "TryAcquireSRWLockShared", 0, -1, RENNEN_LESEN_SPERREN, RENNEN_NICHT_NULL },
    // Hält die Sperre auch nach Ablauf der Zeit wieder
    { "SleepConditionVariableSRW", 1, RENNEN_ENTSPERREN, RENNEN_SPERREN, RENNEN_IMMER },
    { "SleepConditionVariableCS", 1, RENNEN_ENTSPERREN, RENNEN_SPERREN, RENNEN_IMMER },
    { "EnterCriticalSection", 0, -1, RENNEN_SPERREN, RENNEN_IMMER },
    { "TryEnterCriticalSection", 0, -1, RENNEN_SPERREN, RENNEN_NICHT_NULL },
    { "LeaveCriticalSection", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "SetEvent", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "ReleaseSemaphore", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "ReleaseMutex", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "WaitForSingleObject", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
    { "pthread_mutex_lock", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
    { "pthread_mutex_trylock", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
    { "pthread_mutex_unlock", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "pthread_cond_wait", 1, RENNEN_ENTSPERREN, RENNEN_SPERREN, RENNEN_IMMER },
    { "pthread_cond_timedwait", 1, RENNEN_ENTSPERREN, RENNEN_SPERREN, RENNEN_IMMER },
    { "pthread_cond_clockwait", 1, RENNEN_ENTSPERREN, RENNEN_SPERREN, RENNEN_IMMER },
    { "pthread_rwlock_rdlock", 0, -1, RENNEN_LESEN_SPERREN, RENNEN_NULL },
    { "pthread_rwlock_tryrdlock", 0, -1, RENNEN_LESEN_SPERREN, RENNEN_NULL },
    { "pthread_rwlock_wrlock", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
    { "pthread_rwlock_trywrlock", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
    { "pthread_rwlock_unlock", 0, RENNEN_BEIDES_ENTSPERREN, -1, RENNEN_IMMER },
    { "sem_post", 0, RENNEN_ENTSPERREN, -1, RENNEN_IMMER },
    { "sem_wait", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
    { "sem_trywait", 0, -1, RENNEN_SPERREN, RENNEN_NULL },
};

static w32
rennen_heißt(BIS_text_t symbol, const char* name)
{
    size_t länge = strlen(name);
    return symbol.größe == (g64)länge && memcmp(symbol.daten, name, länge) == 0;
}

static const RENNEN_funktion_t*
rennen_funktion(BIS_text_t symbol)
{
    for (size_t i = 0; i < sizeof(rennen_funktionen) / sizeof(rennen_funktionen[0]); ++i)
    {
        if (rennen_heißt(symbol, rennen_funktionen[i].name))
        {
            return &rennen_funktionen[i];
        }
    }
    return NULL;
}

static void
vm_rennen_vor_fremd(SPF_vm_rennen_t* r, n64 kennung, BIS_text_t symbol, const n64* werte, g32 anzahl)
{
    const RENNEN_funktion_t* f = rennen_prüft(r) ? rennen_funktion(symbol) : NULL;
    if (f != NULL && f->vorher >= 0 && f->stelle < anzahl)
    {
        vm_rennen_treffen(r, kennung, werte[f->stelle], (RENNEN_ereignis_e)f->vorher);
    }
}

// struct addrinfo und ADDRINFOW; ohne deren Kopfdateien, die sich unter Windows mit windows.h nicht vertragen
typedef struct RENNEN_namensantwort_t RENNEN_namensantwort_t;
struct RENNEN_namensantwort_t
{
    g32 merkmale;
    g32 familie;
    g32 art;
    g32 protokoll;
#if defined(_WIN32)
    n64 länge;
    void* name;
    void* adresse;
#elif defined(__APPLE__)
    n32 länge;
    void* name;
    void* adresse;
#else
    n32 länge;
    void* adresse;
    void* name;
#endif
    RENNEN_namensantwort_t* nächste;
};

// SecBuffer und SecBufferDesc aus sspi.h
typedef struct RENNEN_sspi_puffer_t
{
    n32 länge;
    n32 art;
    void* daten;
} RENNEN_sspi_puffer_t;

typedef struct RENNEN_sspi_puffer_liste_t
{
    n32 fassung;
    n32 anzahl;
    RENNEN_sspi_puffer_t* puffer;
} RENNEN_sspi_puffer_liste_t;

#define RENNEN_SSPI_SELBST_ANFORDERN 0x100ULL // ISC_REQ_ALLOCATE_MEMORY und ASC_REQ_ALLOCATE_MEMORY
#define RENNEN_SSPI_ZERTIFIKAT       0x53U    // SECPKG_ATTR_REMOTE_CERT_CONTEXT
#define RENNEN_CERT_CONTEXT_GRÖSSE   40ULL

// NCryptKeyName aus ncrypt.h; die Texte sind UTF-16
typedef struct RENNEN_schlüsselname_t
{
    const n16* name;
    const n16* verfahren;
    n32 art;
    n32 merkmale;
} RENNEN_schlüsselname_t;

// Die Antwort liegt in Speicher, den C selbst anfordert. Oft hat ihn kurz vorher ein anderer Faden freigegeben, und dessen
// Zugriffe sähen sonst wie Rennen aus.
static void
rennen_namensantwort_vergessen(SPF_vm_rennen_t* r, const RENNEN_namensantwort_t* a)
{
    for (; a != NULL; a = a->nächste)
    {
        vm_rennen_vergessen(r, (n64)(uintptr_t)a, sizeof(*a));
        vm_rennen_vergessen(r, (n64)(uintptr_t)a->adresse, a->adresse != NULL ? (n64)a->länge : 0);
    }
}

// Auch SChannel fordert seine Ausgabe selbst an, wenn `wunsch` das verlangt; sonst gehören die Puffer dem Programm
static void
rennen_sspi_ausgabe_vergessen(SPF_vm_rennen_t* r, n64 wunsch, const RENNEN_sspi_puffer_liste_t* liste)
{
    if ((wunsch & RENNEN_SSPI_SELBST_ANFORDERN) == 0 || liste == NULL || liste->puffer == NULL)
    {
        return;
    }
    for (n32 i = 0; i < liste->anzahl; ++i)
    {
        const RENNEN_sspi_puffer_t* p = &liste->puffer[i];
        vm_rennen_vergessen(r, (n64)(uintptr_t)p->daten, p->daten != NULL ? (n64)p->länge : 0);
    }
}

static void
rennen_weiten_text_vergessen(SPF_vm_rennen_t* r, const n16* text)
{
    n64 länge = 0;
    while (text != NULL && text[länge] != 0)
    {
        länge += 1;
    }
    vm_rennen_vergessen(r, (n64)(uintptr_t)text, text != NULL ? (länge + 1) * sizeof(*text) : 0);
}

static void
vm_rennen_nach_fremd(
    SPF_vm_rennen_t* r, n64 kennung, BIS_text_t symbol, const n64* werte, g32 anzahl, n64 ergebnis)
{
    if (!rennen_prüft(r))
    {
        return;
    }
    const RENNEN_funktion_t* f = rennen_funktion(symbol);
    if (f != NULL)
    {
        // C füllt bei schmalen Rückgaben nur die unteren Bytes; BOOLEAN hat eines, int und DWORD vier
        n32 kurz = f->erfolg == RENNEN_NICHT_NULL ? (n32)(n8)ergebnis : (n32)ergebnis;
        w32 gelungen = f->erfolg == RENNEN_IMMER || (kurz != 0) == (f->erfolg == RENNEN_NICHT_NULL);
        if (f->nachher >= 0 && f->stelle < anzahl && gelungen)
        {
            vm_rennen_treffen(r, kennung, werte[f->stelle], (RENNEN_ereignis_e)f->nachher);
        }
        return;
    }
    if (anzahl >= 4 && (rennen_heißt(symbol, "getaddrinfo") || rennen_heißt(symbol, "GetAddrInfoW")))
    {
        if ((n32)ergebnis == 0 && werte[3] != 0)
        {
            rennen_namensantwort_vergessen(r, *(RENNEN_namensantwort_t* const*)(uintptr_t)werte[3]);
        }
        return;
    }
    // Auch nach einem Fehler: Dann steht in der Ausgabe die Meldung an die Gegenseite
    if (anzahl >= 12 && rennen_heißt(symbol, "InitializeSecurityContextW"))
    {
        rennen_sspi_ausgabe_vergessen(r, werte[3], (const RENNEN_sspi_puffer_liste_t*)(uintptr_t)werte[9]);
        return;
    }
    if (anzahl >= 9 && rennen_heißt(symbol, "AcceptSecurityContext"))
    {
        rennen_sspi_ausgabe_vergessen(r, werte[3], (const RENNEN_sspi_puffer_liste_t*)(uintptr_t)werte[6]);
        return;
    }
    if (anzahl >= 3 && rennen_heißt(symbol, "QueryContextAttributesW"))
    {
        if ((n32)ergebnis == 0 && (n32)werte[1] == RENNEN_SSPI_ZERTIFIKAT && werte[2] != 0)
        {
            n64 zertifikat = *(const n64*)(uintptr_t)werte[2];
            vm_rennen_vergessen(r, zertifikat, zertifikat != 0 ? RENNEN_CERT_CONTEXT_GRÖSSE : 0);
        }
        return;
    }
    if (anzahl >= 3 && rennen_heißt(symbol, "NCryptEnumKeys"))
    {
        const RENNEN_schlüsselname_t* s = (n32)ergebnis == 0 && werte[2] != 0
            ? *(const RENNEN_schlüsselname_t* const*)(uintptr_t)werte[2] : NULL;
        if (s != NULL)
        {
            vm_rennen_vergessen(r, (n64)(uintptr_t)s, sizeof(*s));
            rennen_weiten_text_vergessen(r, s->name);
            rennen_weiten_text_vergessen(r, s->verfahren);
        }
        return;
    }
    if (ergebnis < SPF_VM_NULLSEITE)
    {
        return;
    }
    if (anzahl >= 3 && rennen_heißt(symbol, "HeapAlloc")) vm_rennen_vergessen(r, ergebnis, werte[2]);
    else if (anzahl >= 4 && rennen_heißt(symbol, "HeapReAlloc")) vm_rennen_vergessen(r, ergebnis, werte[3]);
    else if (anzahl >= 2 && rennen_heißt(symbol, "VirtualAlloc")) vm_rennen_vergessen(r, ergebnis, werte[1]);
    else if (anzahl >= 1 && rennen_heißt(symbol, "malloc")) vm_rennen_vergessen(r, ergebnis, werte[0]);
    else if (anzahl >= 2 && rennen_heißt(symbol, "calloc")) vm_rennen_vergessen(r, ergebnis, werte[0] * werte[1]);
    else if (anzahl >= 2 && rennen_heißt(symbol, "realloc")) vm_rennen_vergessen(r, ergebnis, werte[1]);
    else if (anzahl >= 2 && rennen_heißt(symbol, "aligned_alloc")) vm_rennen_vergessen(r, ergebnis, werte[1]);
    else if (anzahl >= 2 && rennen_heißt(symbol, "mmap") && ergebnis != UINT64_MAX)
    {
        vm_rennen_vergessen(r, ergebnis, werte[1]);
    }
}

// Die Zähler der Speicherwirte sind Statistik: Zwei Fäden, die Speicher anfordern, ordnen sich dadurch nicht
static w32
rennen_ist_zähler(const SPF_vm_rennen_t* r, g32 pc)
{
    static const char ende[] = "std/speicher.sss";
    SPF_ir_ort_t ort = rennen_ort(r, pc);
    if (ort.quelle <= 0)
    {
        return false;
    }
    BIS_text_t name = ((SPF_ir_quelle_t*)bis_sf_element(&r->prog->modul->quellen, (n64)ort.quelle - 1))->name;
    g64 länge = (g64)sizeof(ende) - 1;
    return name.größe >= länge && memcmp(name.daten + name.größe - länge, ende, (size_t)länge) == 0;
}

// Führt die Operation unter der Sperre aus, damit ihre Reihenfolge und die der Uhren übereinstimmen
static w32
vm_rennen_atomar(
    SPF_vm_rennen_t* r, n64 kennung, g32 pc, n8* mem, n64 prüf_größe, const SPF_vm_bereiche_t* bereiche, SPF_ir_op_e op,
    SPF_ir_typ_e typ, n64 adr, SPF_vm_wert_t wert, SPF_vm_wert_t neu, SPF_vm_wert_t* alt)
{
    bis_bs_sperre_sperren(&r->sperre);
    w32 gut = vm_atomar(mem, prüf_größe, bereiche, op, typ, adr, wert, neu, alt);
    if (gut && !r->kein_speicher)
    {
        g64 größe = spf_ir_typ_byte_größe(typ);
        w32 schreibt = op != SPF_IR_OP_ATOMAR_LADEN;
        if (op == SPF_IR_OP_ATOMAR_TAUSCHEN_WENN)
        {
            schreibt = größe == 4 ? (n32)alt->n == (n32)wert.n : alt->n == wert.n;
        }
        w32 ordnet = !rennen_ist_zähler(r, pc);
        if (ordnet && op != SPF_IR_OP_ATOMAR_SPEICHERN)
        {
            rennen_treffen(r, kennung, adr, RENNEN_LESEN_SPERREN);
        }
        rennen_zugriff(r, kennung, adr, (n64)größe, (n8)(RENNEN_ATOMAR | (schreibt ? RENNEN_SCHREIBT : 0)), pc);
        if (ordnet && schreibt)
        {
            rennen_treffen(r, kennung, adr, RENNEN_ENTSPERREN);
        }
    }
    bis_bs_sperre_entsperren(&r->sperre);
    return gut;
}

static void
rennen_text(
    SPF_vm_rennen_t* r, n64 kennung, g32 pc, n8* mem, n64 prüf_größe, const SPF_vm_bereiche_t* bereiche, n64 adr)
{
    const char* daten = NULL;
    n64 länge = 0;
    if (vm_text_lesen(mem, prüf_größe, bereiche, adr, &daten, &länge))
    {
        vm_rennen_zugriff(r, kennung, adr, 16, 0, pc);
        vm_rennen_zugriff(r, kennung, (n64)(uintptr_t)daten, länge, 0, pc);
    }
}

// Meldet der Prüfung, was der Befehl gleich liest und schreibt; atomare Operationen gehen über `vm_rennen_atomar`
static void
vm_rennen_vor_befehl(
    SPF_vm_rennen_t* r, n64 kennung, g32 pc, n8* mem, n64 prüf_größe, const SPF_vm_bereiche_t* bereiche,
    const SPF_vm_befehl_t* bef, const SPF_vm_wert_t* regs, n64 sp)
{
    switch (bef->op)
    {
        case SPF_IR_OP_ALLOKA:
            vm_rennen_vergessen(r, vm_adresse(mem, vm_ausrichten(sp, 8)), bef->imm_ganz > 0 ? (n64)bef->imm_ganz : 8);
            break;
        case SPF_IR_OP_LADEN:
            vm_rennen_zugriff(r, kennung, regs[bef->a].n, (n64)spf_ir_typ_byte_größe(bef->typ), 0, pc);
            break;
        case SPF_IR_OP_SPEICHERN:
            vm_rennen_zugriff(r, kennung, regs[bef->a].n, (n64)spf_ir_typ_byte_größe(bef->typ), RENNEN_SCHREIBT, pc);
            break;
        case SPF_IR_OP_NULLEN:
            vm_rennen_zugriff(
                r, kennung, regs[bef->a].n, bef->imm_ganz > 0 ? (n64)bef->imm_ganz : 0, RENNEN_SCHREIBT, pc);
            break;
        case SPF_IR_OP_KOPIEREN:
        {
            n64 größe = bef->imm_ganz > 0 ? (n64)bef->imm_ganz : 0;
            vm_rennen_zugriff(r, kennung, regs[bef->b].n, größe, 0, pc);
            vm_rennen_zugriff(r, kennung, regs[bef->a].n, größe, RENNEN_SCHREIBT, pc);
        } break;
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        {
            n64 größe = regs[bis_sf_wert(&r->prog->aufruf_argumente, (n64)bef->arg_start)].n;
            if (bef->op != SPF_IR_OP_SPEICHER_SETZEN)
            {
                vm_rennen_zugriff(r, kennung, regs[bef->b].n, größe, 0, pc);
            }
            vm_rennen_zugriff(r, kennung, regs[bef->a].n, größe,
                bef->op == SPF_IR_OP_SPEICHER_VERGLEICHEN ? 0 : RENNEN_SCHREIBT, pc);
        } break;
        case SPF_IR_OP_TEXT_VERGLEICHEN:
            rennen_text(r, kennung, pc, mem, prüf_größe, bereiche, regs[bef->a].n);
            rennen_text(r, kennung, pc, mem, prüf_größe, bereiche, regs[bef->b].n);
            break;
        case SPF_IR_OP_AUSGABE:
            if (bef->imm_ganz == SYN_AUSGABE_ROH_TEXT || bef->imm_ganz == SYN_AUSGABE_ROH ||
                (bef->typ == SPF_IR_TYP_TEXT && bef->imm_ganz != SYN_AUSGABE_ANFANG &&
                 bef->imm_ganz != SYN_AUSGABE_ENDE && bef->imm_ganz != SYN_AUSGABE_DEZIMAL_BYTES))
            {
                rennen_text(r, kennung, pc, mem, prüf_größe, bereiche, regs[bef->a].n);
            }
            break;
        default:
            break;
    }
}
