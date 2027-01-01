// Prüfung auf Datenrennen in der VM (k/parallel-programming.md Abschnitt 6.2), eingebunden von vm_faden.c.
//
// Zwei Zugriffe auf dieselben Bytes sind ein Rennen, wenn mindestens einer schreibt, nicht beide atomar sind und keine
// Synchronisation sie ordnet. Die Ordnung verfolgen Vektoruhren: Jeder Faden zählt seine Abschnitte und kennt den
// Stand aller anderen, soweit er über Start, Warten, Sperren und atomare Operationen davon erfahren hat. Je acht
// Bytes Speicher merkt sich ein Schatten die letzten vier Zugriffe; ein älterer kann dabei verloren gehen, ein
// gemeldetes Rennen ist aber immer eines.
//
// `kennung` ist hier immer der Platz einer Uhr, nicht die Nummer des Fadens: 0 gehört dem Hauptfaden, jeder andere Faden und
// jede Faser bekommt beim Start einen. Eine Uhr kennt den Stand aller Plätze, viele Fasern dürfen also nicht viele Plätze
// brauchen. Erst wenn alle vergeben sind, geht der am längsten freie weiter, und ist keiner frei, teilen sich mehrere einen.
// Wer denselben Platz hat, gilt als geordnet: Rennen können dadurch fehlen, falsche entstehen nie.
//
// Die Sperren: `sperre` schützt Uhren, Treffpunkte und Plätze, `meldesperre` die Meldungen, und der Schatten ist auf Fächer
// mit je einer verteilt, damit sich nicht alle Fäden bei jedem Zugriff in die Quere kommen. Genommen werden sie nur in der
// Reihenfolge `lauf->sperre`, `sperre`, Fach, `meldesperre`. Seine eigene Uhr liest ein Faden ohne Sperre, denn außer ihm
// ändert sie nur, wer sich den Platz mit ihm teilt; dann ist sie vielleicht schon weiter.
// Der Speicher kommt vom Betriebssystem, denn aufgegebene Fäden rufen noch an.

#define RENNEN_SEITE       4096ULL
#define RENNEN_ZELLEN      4
#define RENNEN_BLOCK       (1024ULL * 1024ULL)
#define RENNEN_FACH_BITS   6
#define RENNEN_FÄCHER      (1 << RENNEN_FACH_BITS)
#define RENNEN_FACH_BLOCK  (256ULL * 1024ULL)
#define RENNEN_MELDUNGEN   20
#define RENNEN_ANFANG      64 // Plätze eines neuen Verzeichnisses
#define RENNEN_PLÄTZE      1024

enum { RENNEN_SCHREIBT = 1, RENNEN_ATOMAR = 2 };

typedef struct RENNEN_zelle_t
{
    n32 zeit;
    n32 faden; // Platz der Uhr + 1; 0: leer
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
    n32* stände; // Index: Platz der Uhr
    n64 anzahl;
} RENNEN_uhr_t;

// Wem ein Platz ab einem Stand seiner Uhr gehörte, für die Meldung
typedef struct RENNEN_besitzer_t RENNEN_besitzer_t;
struct RENNEN_besitzer_t
{
    RENNEN_besitzer_t* vorher;
    n32 ab;
    n32 index; // `thread_index`
    w32 ist_faser;
    w32 geteilt; // noch jemand benutzt den Platz: Wer es war, ist nicht zu sagen
};

typedef struct RENNEN_platz_t
{
    RENNEN_uhr_t uhr;
    RENNEN_besitzer_t* besitzer; // der letzte zuerst; NULL: Hauptfaden
    n32 lebende;
    n32 nächster_freier; // 0: keiner
} RENNEN_platz_t;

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

typedef struct RENNEN_vorrat_t
{
    RENNEN_stück_t* stück;
    n64 block;
} RENNEN_vorrat_t;

// Die Seiten, deren Nummer hierher gestreut wird
typedef struct RENNEN_fach_t
{
    BIS_sperre_t sperre;
    RENNEN_vorrat_t vorrat;
    RENNEN_verzeichnis_t seiten; // Seitennummer -> RENNEN_schatten_t
    n64 verdrängen; // reihum
    n8 abstand[64]; // zwei Sperren sollen nicht in derselben Cachezeile liegen
} RENNEN_fach_t;

typedef struct SPF_vm_rennen_t
{
    BIS_sperre_t sperre;
    const SPF_vm_programm_t* prog;
    FILE* ausgabe;
    RENNEN_vorrat_t vorrat;
    RENNEN_fach_t fächer[RENNEN_FÄCHER];
    RENNEN_verzeichnis_t treffpunkte; // Adresse oder Kennung -> RENNEN_treffpunkt_t
    RENNEN_platz_t plätze[RENNEN_PLÄTZE];
    n64 plätze_benutzt; // ohne den des Hauptfadens; die dahinter waren noch nie vergeben
    n32 erster_freier;  // 0: keiner
    n32 letzter_freier;
    n64 teilen;         // reihum
    w32 geteilt;        // es lebten einmal mehr, als es Plätze gibt
    w32 mehrere;    // ab dem ersten gestarteten Faden; vorher kann nichts rennen
    w32 kein_speicher; // atomar
    BIS_sperre_t meldesperre;
    n64 anzahl;
    SPF_ir_ort_t gemeldet[RENNEN_MELDUNGEN][2];
} SPF_vm_rennen_t;

static w32
rennen_voll(const SPF_vm_rennen_t* r)
{
    return __atomic_load_n(&r->kein_speicher, __ATOMIC_RELAXED);
}

static void*
rennen_anfordern(SPF_vm_rennen_t* r, RENNEN_vorrat_t* v, n64 größe)
{
    größe = vm_ausrichten(größe, 16);
    n64 kopf = vm_ausrichten(sizeof(RENNEN_stück_t), 16);
    if (v->stück == NULL || v->stück->belegt + größe > v->block)
    {
        n64 gesamt = kopf + größe > v->block ? kopf + größe : v->block;
        RENNEN_stück_t* neu = (RENNEN_stück_t*)vm_lauf_anfordern(gesamt);
        if (neu == NULL)
        {
            __atomic_store_n(&r->kein_speicher, true, __ATOMIC_RELAXED);
            return NULL;
        }
        neu->vorher = v->stück;
        neu->belegt = kopf;
        v->stück = neu;
    }
    void* erg = (n8*)v->stück + v->stück->belegt;
    v->stück->belegt += größe;
    return erg;
}

static void
rennen_vorrat_freigeben(RENNEN_vorrat_t* v)
{
    while (v->stück != NULL)
    {
        RENNEN_stück_t* vorher = v->stück->vorher;
        bis_betriebssystem_speicher_freigeben(v->stück);
        v->stück = vorher;
    }
}

static RENNEN_fach_t*
rennen_fach(SPF_vm_rennen_t* r, n64 seite)
{
    return &r->fächer[(seite * 0x9E3779B97F4A7C15ULL) >> (64 - RENNEN_FACH_BITS)];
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
rennen_eintrag(SPF_vm_rennen_t* r, RENNEN_vorrat_t* vorrat, RENNEN_verzeichnis_t* v, n64 schlüssel, n64 größe)
{
    void* erg = rennen_nachschlagen(v, schlüssel);
    if (erg != NULL)
    {
        return erg;
    }
    if ((v->anzahl + 1) * 2 > v->platz)
    {
        RENNEN_verzeichnis_t neu = { .platz = v->platz > 0 ? v->platz * 2 : RENNEN_ANFANG, .anzahl = v->anzahl };
        neu.schlüssel = (n64*)rennen_anfordern(r, vorrat, neu.platz * sizeof(n64));
        neu.werte = (void**)rennen_anfordern(r, vorrat, neu.platz * sizeof(void*));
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
    erg = rennen_anfordern(r, vorrat, größe);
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
        n32* neu = (n32*)rennen_anfordern(r, &r->vorrat, platz * sizeof(n32));
        if (neu == NULL)
        {
            return false;
        }
        if (uhr->anzahl > 0)
        {
            memcpy(neu, uhr->stände, (size_t)uhr->anzahl * sizeof(n32));
        }
        // In dieser Reihenfolge, denn der Besitzer liest ohne Sperre; die alten Stände bleiben lesbar
        __atomic_store_n(&uhr->stände, neu, __ATOMIC_RELEASE);
        __atomic_store_n(&uhr->anzahl, platz, __ATOMIC_RELEASE);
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

// Die Uhr eines Platzes; NULL: kein Speicher
static RENNEN_uhr_t*
rennen_uhr(SPF_vm_rennen_t* r, n64 kennung)
{
    RENNEN_uhr_t* uhr = &r->plätze[kennung].uhr;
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
        r->vorrat.block = RENNEN_BLOCK;
        bis_bs_sperre_init(&r->sperre);
        bis_bs_sperre_init(&r->meldesperre);
        for (g32 i = 0; i < RENNEN_FÄCHER; ++i)
        {
            r->fächer[i].vorrat.block = RENNEN_FACH_BLOCK;
            bis_bs_sperre_init(&r->fächer[i].sperre);
        }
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
    for (g32 i = 0; i < RENNEN_FÄCHER; ++i)
    {
        rennen_vorrat_freigeben(&r->fächer[i].vorrat);
        bis_bs_sperre_zerstören(&r->fächer[i].sperre);
    }
    rennen_vorrat_freigeben(&r->vorrat);
    bis_bs_sperre_zerstören(&r->meldesperre);
    bis_bs_sperre_zerstören(&r->sperre);
    bis_betriebssystem_speicher_freigeben(r);
}

// Ein aufgegebener Faden prüft vielleicht noch
static void
vm_rennen_ergebnis(SPF_vm_rennen_t* r, SPF_backend_ergebnis_t* erg)
{
    bis_bs_sperre_sperren(&r->sperre);
    erg->datenrennen_geteilt = r->geteilt;
    bis_bs_sperre_entsperren(&r->sperre);
    bis_bs_sperre_sperren(&r->meldesperre);
    erg->datenrennen = r->anzahl;
    bis_bs_sperre_entsperren(&r->meldesperre);
    erg->datenrennen_unvollständig = rennen_voll(r);
}

// Wem der Platz gehörte, als seine Uhr auf `zeit` stand; NULL: dem Hauptfaden
static const RENNEN_besitzer_t*
rennen_besitzer(const SPF_vm_rennen_t* r, n64 kennung, n32 zeit)
{
    const RENNEN_besitzer_t* b = __atomic_load_n(&r->plätze[kennung].besitzer, __ATOMIC_ACQUIRE);
    while (b != NULL && b->ab > zeit)
    {
        b = b->vorher;
    }
    return b;
}

static void
rennen_seite_ausgeben(SPF_vm_rennen_t* r, const char* anfang, const RENNEN_besitzer_t* wer, n8 art, g32 pc)
{
    fprintf(r->ausgabe, "  %s ", anfang);
    if (wer == NULL)
    {
        fprintf(r->ausgabe, "der Hauptfaden ");
    }
    else if (wer->geteilt)
    {
        fprintf(r->ausgabe, "%s ", wer->ist_faser ? "eine Faser" : "ein Faden");
    }
    else
    {
        fprintf(r->ausgabe, "%s %u ", wer->ist_faser ? "Faser" : "Faden", (unsigned)wer->index);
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

// Meldet ein Rennen einmal je Paar von Quellstellen: `x += 1` liest und schreibt, ist aber ein Fehler. Unter `meldesperre`
static void
rennen_melden_gesperrt(SPF_vm_rennen_t* r, const RENNEN_zelle_t* früher, n64 kennung, n32 zeit, n8 art, g32 pc)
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
    const RENNEN_besitzer_t* wer = rennen_besitzer(r, kennung, zeit);
    const RENNEN_besitzer_t* vorher = rennen_besitzer(r, (n64)früher->faden - 1, früher->zeit);
    g32 fasern = (wer != NULL && wer->ist_faser) + (vorher != NULL && vorher->ist_faser);
    fprintf(r->ausgabe, "Datenrennen: %s greifen ohne Ordnung auf denselben Speicher zu.\n",
        fasern == 2 ? "Zwei Fasern" : fasern == 1 ? "Ein Faden und eine Faser" : "Zwei Fäden");
    rennen_seite_ausgeben(r, "Hier: ", wer, art, pc);
    rennen_seite_ausgeben(r, "Davor:", vorher, früher->art, früher->pc);
    if (r->anzahl == RENNEN_MELDUNGEN)
    {
        fprintf(r->ausgabe, "Weitere Datenrennen werden nicht mehr gemeldet.\n");
    }
    fflush(r->ausgabe);
}

static void
rennen_melden(SPF_vm_rennen_t* r, const RENNEN_zelle_t* früher, n64 kennung, n32 zeit, n8 art, g32 pc)
{
    bis_bs_sperre_sperren(&r->meldesperre);
    rennen_melden_gesperrt(r, früher, kennung, zeit, art, pc);
    bis_bs_sperre_entsperren(&r->meldesperre);
}

// Der Teil eines Zugriffs, der in einer Seite liegt; unter der Sperre ihres Fachs
static void
rennen_seite_zugriff(
    SPF_vm_rennen_t* r, RENNEN_fach_t* fach, RENNEN_schatten_t* schatten, n64 kennung, n64 adr, n64 ende, n8 art, g32 pc)
{
    const RENNEN_uhr_t* uhr = &r->plätze[kennung].uhr;
    n64 uhr_anzahl = __atomic_load_n(&uhr->anzahl, __ATOMIC_ACQUIRE);
    const n32* stände = __atomic_load_n(&uhr->stände, __ATOMIC_ACQUIRE);
    if (uhr_anzahl <= kennung)
    {
        return; // beim Start fehlte der Speicher
    }
    n32 zeit = stände[kennung];
    for (n64 korn = adr & ~7ULL; korn < ende; korn += 8)
    {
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
            w32 davor = anderer == kennung || (anderer < uhr_anzahl && z->zeit <= stände[anderer]);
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
                rennen_melden(r, z, kennung, zeit, art, pc);
            }
        }
        if (ziel == NULL)
        {
            ziel = &zellen[fach->verdrängen++ % RENNEN_ZELLEN];
        }
        *ziel = (RENNEN_zelle_t){
            .zeit = zeit, .faden = (n32)kennung + 1, .pc = pc, .maske = maske, .art = art };
    }
}

static void
rennen_zugriff(SPF_vm_rennen_t* r, n64 kennung, n64 adr, n64 größe, n8 art, g32 pc)
{
    n64 ende = adr + größe;
    while (adr < ende && !rennen_voll(r))
    {
        n64 seite = adr / RENNEN_SEITE;
        n64 bis = (seite + 1) * RENNEN_SEITE < ende ? (seite + 1) * RENNEN_SEITE : ende;
        RENNEN_fach_t* fach = rennen_fach(r, seite);
        bis_bs_sperre_sperren(&fach->sperre);
        RENNEN_schatten_t* schatten =
            (RENNEN_schatten_t*)rennen_eintrag(r, &fach->vorrat, &fach->seiten, seite, sizeof(RENNEN_schatten_t));
        if (schatten != NULL)
        {
            rennen_seite_zugriff(r, fach, schatten, kennung, adr, bis, art, pc);
        }
        bis_bs_sperre_entsperren(&fach->sperre);
        adr = bis;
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
    rennen_zugriff(r, kennung, adr, größe, art, pc);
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
    for (n64 a = adr & ~7ULL; a < ende;)
    {
        n64 seitenende = (a / RENNEN_SEITE + 1) * RENNEN_SEITE;
        n64 bis = seitenende < ende ? seitenende : ende;
        RENNEN_fach_t* fach = rennen_fach(r, a / RENNEN_SEITE);
        bis_bs_sperre_sperren(&fach->sperre);
        RENNEN_schatten_t* schatten = (RENNEN_schatten_t*)rennen_nachschlagen(&fach->seiten, a / RENNEN_SEITE);
        if (schatten != NULL)
        {
            memset(schatten->zellen[(a % RENNEN_SEITE) / 8], 0, (size_t)((bis - a) / 8) * sizeof(schatten->zellen[0]));
        }
        bis_bs_sperre_entsperren(&fach->sperre);
        a = bis;
    }
}

static void
rennen_weiterzählen(RENNEN_uhr_t* uhr, n64 kennung)
{
    __atomic_store_n(&uhr->stände[kennung], uhr->stände[kennung] + 1, __ATOMIC_RELAXED);
}

// Unter `sperre`: ein noch nie benutzter Platz, sonst der am längsten freie, sonst einer, den schon jemand hat
static n64
rennen_platz_wählen(SPF_vm_rennen_t* r)
{
    if (r->plätze_benutzt < RENNEN_PLÄTZE - 1)
    {
        return ++r->plätze_benutzt;
    }
    n64 erg = r->erster_freier;
    if (erg == 0)
    {
        r->geteilt = true;
        return r->teilen++ % (RENNEN_PLÄTZE - 1) + 1;
    }
    r->erster_freier = r->plätze[erg].nächster_freier;
    r->letzter_freier = r->erster_freier != 0 ? r->letzter_freier : 0;
    r->plätze[erg].nächster_freier = 0;
    return erg;
}

// Liefert den Platz für einen neuen Faden oder eine neue Faser; sie kennen alles, was bisher im startenden geschah
static n64
vm_rennen_starten(SPF_vm_rennen_t* r, n64 starter, n32 index, w32 ist_faser)
{
    if (r == NULL)
    {
        return 0;
    }
    bis_bs_sperre_sperren(&r->sperre);
    __atomic_store_n(&r->mehrere, true, __ATOMIC_RELEASE);
    n64 neu = rennen_platz_wählen(r);
    RENNEN_platz_t* platz = &r->plätze[neu];
    platz->lebende += 1;
    RENNEN_uhr_t* ziel = rennen_uhr(r, neu);
    RENNEN_uhr_t* quelle = rennen_uhr(r, starter);
    RENNEN_besitzer_t* besitzer = (RENNEN_besitzer_t*)rennen_anfordern(r, &r->vorrat, sizeof(RENNEN_besitzer_t));
    if (ziel != NULL && quelle != NULL && besitzer != NULL)
    {
        if (platz->lebende == 1)
        {
            // Was der vorige Besitzer von anderen wusste, weiß der neue nicht
            n32 stand = ziel->stände[neu];
            memset(ziel->stände, 0, (size_t)ziel->anzahl * sizeof(n32));
            ziel->stände[neu] = stand;
        }
        rennen_uhr_verbinden(r, ziel, quelle);
        rennen_weiterzählen(ziel, neu);
        rennen_weiterzählen(quelle, starter);
        *besitzer = (RENNEN_besitzer_t){ .vorher = platz->besitzer, .ab = ziel->stände[neu], .index = index,
            .ist_faser = ist_faser, .geteilt = platz->lebende > 1 };
        __atomic_store_n(&platz->besitzer, besitzer, __ATOMIC_RELEASE);
    }
    bis_bs_sperre_entsperren(&r->sperre);
    return neu;
}

// Unter `sperre`
static void
rennen_platz_freigeben(SPF_vm_rennen_t* r, n64 kennung)
{
    RENNEN_platz_t* platz = &r->plätze[kennung];
    platz->lebende -= 1;
    if (platz->lebende > 0)
    {
        return;
    }
    if (r->letzter_freier != 0) r->plätze[r->letzter_freier].nächster_freier = (n32)kennung;
    else r->erster_freier = (n32)kennung;
    r->letzter_freier = (n32)kennung;
}

// Der Faden oder die Faser auf diesem Platz ist zu Ende, und niemand wartet darauf
static void
vm_rennen_beenden(SPF_vm_rennen_t* r, n64 kennung)
{
    if (r == NULL)
    {
        return;
    }
    bis_bs_sperre_sperren(&r->sperre);
    rennen_platz_freigeben(r, kennung);
    bis_bs_sperre_entsperren(&r->sperre);
}

// Wer gewartet hat, kennt danach alles aus dem beendeten Faden
static void
vm_rennen_warten(SPF_vm_rennen_t* r, n64 wartender, n64 beendeter)
{
    if (r == NULL)
    {
        return;
    }
    bis_bs_sperre_sperren(&r->sperre);
    RENNEN_uhr_t* ziel = rennen_uhr(r, wartender);
    if (ziel != NULL)
    {
        rennen_uhr_verbinden(r, ziel, &r->plätze[beendeter].uhr);
    }
    rennen_platz_freigeben(r, beendeter);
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
        : (RENNEN_treffpunkt_t*)rennen_eintrag(r, &r->vorrat, &r->treffpunkte, schlüssel, sizeof(RENNEN_treffpunkt_t));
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

static w32
rennen_steht_in(const SPF_vm_rennen_t* r, g32 pc, const char* ende)
{
    SPF_ir_ort_t ort = rennen_ort(r, pc);
    if (ort.quelle <= 0)
    {
        return false;
    }
    BIS_text_t name = ((SPF_ir_quelle_t*)bis_sf_element(&r->prog->modul->quellen, (n64)ort.quelle - 1))->name;
    g64 länge = (g64)strlen(ende);
    return name.größe >= länge && memcmp(name.daten + name.größe - länge, ende, (size_t)länge) == 0;
}

// Was eine gelungene atomare Operation vor und nach sich ordnet, -1: nichts
typedef struct RENNEN_ordnung_t
{
    g8 vorher;
    g8 nachher;
} RENNEN_ordnung_t;

#define RENNEN_WORT_SCHREIBT 1073741824ULL // LESER_SCHREIBT in d/std/parallel.sss

// Die Sperren in Programmen mit Fasern bestehen aus atomaren Operationen (»Wort…« in d/std/parallel.sss). Ordneten die wie alle
// anderen, stünde auch ein Leser nach dem vorigen, und wer unter der Lesesperre schreibt, fiele nicht auf. Also gilt hier
// dasselbe wie für die Sperren des Betriebssystems: Nehmen gibt nichts weiter, und Leser ordnen nur gegen Schreiber.
static RENNEN_ordnung_t
rennen_wort_ordnung(SPF_ir_op_e op, n64 wert, n64 neu, w32 schreibt)
{
    RENNEN_ordnung_t erg = { .vorher = RENNEN_LESEN_SPERREN, .nachher = -1 };
    switch (op)
    {
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            if (schreibt && neu == RENNEN_WORT_SCHREIBT) erg.vorher = RENNEN_SPERREN;
            else if (schreibt && neu == 0) erg.nachher = RENNEN_LESEN_ENTSPERREN; // der letzte Leser, und jemand wartet
            break;
        case SPF_IR_OP_ATOMAR_ADDIEREN:
            erg.nachher = wert == UINT64_MAX ? RENNEN_LESEN_ENTSPERREN : RENNEN_ENTSPERREN; // ein Leser geht, oder es weckt jemand
            break;
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
            erg.nachher = wert == 0 ? RENNEN_ENTSPERREN : -1;
            break;
        default:
            break;
    }
    return erg;
}

static RENNEN_ordnung_t
rennen_ordnung(const SPF_vm_rennen_t* r, g32 pc, SPF_ir_op_e op, n64 wert, n64 neu, w32 schreibt)
{
    // Die Zähler der Speicherwirte sind Statistik: Zwei Fäden, die Speicher anfordern, ordnen sich dadurch nicht
    if (rennen_steht_in(r, pc, "std/speicher.sss"))
    {
        return (RENNEN_ordnung_t){ .vorher = -1, .nachher = -1 };
    }
    if (rennen_steht_in(r, pc, "std/parallel.sss"))
    {
        return rennen_wort_ordnung(op, wert, neu, schreibt);
    }
    return (RENNEN_ordnung_t){ .vorher = op != SPF_IR_OP_ATOMAR_SPEICHERN ? RENNEN_LESEN_SPERREN : -1,
        .nachher = schreibt ? RENNEN_ENTSPERREN : -1 };
}

// Führt die Operation unter der Sperre aus, damit ihre Reihenfolge und die der Uhren übereinstimmen
static w32
vm_rennen_atomar(
    SPF_vm_rennen_t* r, n64 kennung, g32 pc, n8* mem, n64 prüf_größe, const SPF_vm_bereiche_t* bereiche, SPF_ir_op_e op,
    SPF_ir_typ_e typ, n64 adr, SPF_vm_wert_t wert, SPF_vm_wert_t neu, SPF_vm_wert_t* alt)
{
    bis_bs_sperre_sperren(&r->sperre);
    w32 gut = vm_atomar(mem, prüf_größe, bereiche, op, typ, adr, wert, neu, alt);
    if (gut && !rennen_voll(r))
    {
        g64 größe = spf_ir_typ_byte_größe(typ);
        w32 schreibt = op != SPF_IR_OP_ATOMAR_LADEN;
        if (op == SPF_IR_OP_ATOMAR_TAUSCHEN_WENN)
        {
            schreibt = größe == 4 ? (n32)alt->n == (n32)wert.n : alt->n == wert.n;
        }
        RENNEN_ordnung_t ordnung = rennen_ordnung(r, pc, op, wert.n, neu.n, schreibt);
        if (ordnung.vorher >= 0)
        {
            rennen_treffen(r, kennung, adr, (RENNEN_ereignis_e)ordnung.vorher);
        }
        rennen_zugriff(r, kennung, adr, (n64)größe, (n8)(RENNEN_ATOMAR | (schreibt ? RENNEN_SCHREIBT : 0)), pc);
        if (ordnung.nachher >= 0)
        {
            rennen_treffen(r, kennung, adr, (RENNEN_ereignis_e)ordnung.nachher);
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
