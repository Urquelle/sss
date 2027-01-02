#include "bis/bs.h"

#include <dirent.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>

#if defined(MAP_ANONYMOUS)
#define BIS_POSIX_MAP_ANON MAP_ANONYMOUS
#elif defined(MAP_ANON)
#define BIS_POSIX_MAP_ANON MAP_ANON
#endif

#define BIS_POSIX_SPEICHER_KOPF_GRÖSSE 16

BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(bis_betriebssystem_speicher_anfordern)
{
    if (größe <= 0)
    {
        return NULL;
    }

#if defined(BIS_POSIX_MAP_ANON)
    n64 anforderung = (n64)größe;
    if (anforderung > (n64)SIZE_MAX - BIS_POSIX_SPEICHER_KOPF_GRÖSSE)
    {
        return NULL;
    }

    size_t gesamt = (size_t)(anforderung + BIS_POSIX_SPEICHER_KOPF_GRÖSSE);
    void* basis = mmap(
        NULL,
        gesamt,
        PROT_READ | PROT_WRITE,
        MAP_PRIVATE | BIS_POSIX_MAP_ANON,
        -1,
        0);
    if (basis == MAP_FAILED)
    {
        return NULL;
    }

    size_t* kopf = (size_t*)basis;
    *kopf = gesamt;
    return (g8*)basis + BIS_POSIX_SPEICHER_KOPF_GRÖSSE;
#else
    return calloc(1, (size_t)größe);
#endif
}

BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(bis_betriebssystem_speicher_freigeben)
{
    if (zgr == NULL)
    {
        return;
    }

#if defined(BIS_POSIX_MAP_ANON)
    void* basis = (g8*)zgr - BIS_POSIX_SPEICHER_KOPF_GRÖSSE;
    size_t gesamt = *((size_t*)basis);
    munmap(basis, gesamt);
#else
    free(zgr);
#endif
}

#include "bis/bs_posix_gemeinsam.c"

w32
bis_bs_vollständiger_pfad(const char* dateiname, char* ziel, g64 ziel_größe)
{
    if (dateiname == NULL || dateiname[0] == '\0' || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    char* aufgelöst = realpath(dateiname, NULL);
    if (aufgelöst != NULL)
    {
        size_t länge = strlen(aufgelöst);
        if (länge + 1 > (size_t)ziel_größe)
        {
            free(aufgelöst);
            return false;
        }
        memcpy(ziel, aufgelöst, länge + 1);
        free(aufgelöst);
        return true;
    }

    if (dateiname[0] == '/')
    {
        size_t länge = strlen(dateiname);
        if (länge + 1 > (size_t)ziel_größe)
        {
            return false;
        }
        memcpy(ziel, dateiname, länge + 1);
        return true;
    }

    char arbeitsverzeichnis[1024];
    if (getcwd(arbeitsverzeichnis, sizeof(arbeitsverzeichnis)) == NULL)
    {
        return false;
    }

    size_t av_länge = strlen(arbeitsverzeichnis);
    const char* trenner = (av_länge > 0 && arbeitsverzeichnis[av_länge - 1] == '/') ? "" : "/";
    int geschrieben = snprintf(ziel, (size_t)ziel_größe, "%s%s%s", arbeitsverzeichnis, trenner, dateiname);
    if (geschrieben < 0 || (g64)geschrieben >= ziel_größe)
    {
        return false;
    }

    return true;
}

w32
bis_bs_programm_verzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    ssize_t n = readlink("/proc/self/exe", ziel, (size_t)ziel_größe - 1);
    if (n <= 0)
    {
        return false;
    }
    while (n > 0 && ziel[n - 1] != '/')
    {
        --n;
    }
    if (n == 0)
    {
        return false;
    }
    ziel[n - 1] = '\0';
    return true;
}

w32
bis_bs_datei_umbenennen(const char* von, const char* nach)
{
    return von != NULL && nach != NULL && rename(von, nach) == 0;
}

w32
bis_bs_programm_suchen(const char* name, char* ziel, g64 ziel_größe)
{
    if (name == NULL || name[0] == '\0' || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    w32 ist_pfad = strchr(name, '/') != NULL;
    const char* rest = ist_pfad ? "" : getenv("PATH");
    while (rest != NULL)
    {
        const char* ende = strchr(rest, ':');
        int länge = ende != NULL ? (int)(ende - rest) : (int)strlen(rest);
        // Ein leerer Eintrag in PATH meint das aktuelle Verzeichnis
        int n = ist_pfad
            ? snprintf(ziel, (size_t)ziel_größe, "%s", name)
            : snprintf(ziel, (size_t)ziel_größe, "%.*s/%s", länge > 0 ? länge : 1, länge > 0 ? rest : ".", name);
        struct stat st;
        if (n > 0 && (g64)n < ziel_größe && stat(ziel, &st) == 0 && S_ISREG(st.st_mode) && access(ziel, X_OK) == 0)
        {
            return true;
        }
        rest = ende != NULL ? ende + 1 : NULL;
    }
    return false;
}

w32
bis_bs_zwischenspeicher_verzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    // Relative Pfade in XDG_CACHE_HOME sind laut XDG-Spezifikation zu ignorieren
    const char* basis = getenv("XDG_CACHE_HOME");
    const char* unterordner = "";
    if (basis == NULL || basis[0] != '/')
    {
        basis = getenv("HOME");
        unterordner = "/.cache";
        if (basis == NULL || basis[0] != '/')
        {
            return false;
        }
    }

    static const char* const ordner[] = { "", "/sss" };
    for (size_t i = 0; i < sizeof(ordner) / sizeof(ordner[0]); ++i)
    {
        int n = snprintf(ziel, (size_t)ziel_größe, "%s%s%s", basis, unterordner, ordner[i]);
        if (n <= 0 || (g64)n >= ziel_größe || (mkdir(ziel, 0700) != 0 && errno != EEXIST))
        {
            return false;
        }
    }
    return true;
}

w32
bis_bs_zustand_verzeichnis(char* ziel, g64 ziel_größe)
{
    // Relative Pfade in XDG_STATE_HOME sind laut XDG-Spezifikation zu ignorieren
    static const char* const im_heim[] = { "/.local", "/.local/state", "/.local/state/sss" };
    static const char* const in_xdg[] = { "", "/sss" };
    const char* basis = getenv("XDG_STATE_HOME");
    w32 xdg = basis != NULL && basis[0] == '/';
    if (!xdg)
    {
        basis = getenv("HOME");
    }
    if (ziel == NULL || ziel_größe <= 1 || basis == NULL || basis[0] != '/')
    {
        return false;
    }
    const char* const* ordner = xdg ? in_xdg : im_heim;
    size_t anzahl = xdg ? sizeof(in_xdg) / sizeof(in_xdg[0]) : sizeof(im_heim) / sizeof(im_heim[0]);
    for (size_t i = 0; i < anzahl; ++i)
    {
        int n = snprintf(ziel, (size_t)ziel_größe, "%s%s", basis, ordner[i]);
        if (n <= 0 || (g64)n >= ziel_größe || (mkdir(ziel, 0700) != 0 && errno != EEXIST))
        {
            return false;
        }
    }
    return true;
}

w32
bis_bs_datei_anhängen(const char* pfad, BIS_text_t text)
{
    int fd = open(pfad, O_WRONLY | O_CREAT | O_APPEND, 0600);
    if (fd < 0)
    {
        return false;
    }
    // Ein einziger Ruf: Zwei Sitzungen zugleich mischen ihre Zeilen dann nicht
    ssize_t n = write(fd, text.daten, (size_t)text.größe);
    return close(fd) == 0 && n == (ssize_t)text.größe;
}

static struct termios bis_posix_konsole_vorher;
static struct sigaction bis_posix_fenster_vorher;
static w32 bis_posix_konsole_ist_roh;

static void
bis_posix_fenster_geändert(int signal)
{
    (void)signal; // nur, damit `poll` aufwacht
}

w32
bis_bs_konsole_roh(w32 ein)
{
    if (ein == bis_posix_konsole_ist_roh)
    {
        return true;
    }
    if (!ein)
    {
        bis_posix_konsole_ist_roh = false;
        sigaction(SIGWINCH, &bis_posix_fenster_vorher, NULL);
        return tcsetattr(STDIN_FILENO, TCSADRAIN, &bis_posix_konsole_vorher) == 0;
    }

    const char* art = getenv("TERM");
    if (!isatty(STDIN_FILENO) || !isatty(STDOUT_FILENO) || art == NULL || art[0] == '\0' || strcmp(art, "dumb") == 0 ||
        tcgetattr(STDIN_FILENO, &bis_posix_konsole_vorher) != 0)
    {
        return false;
    }
    struct termios roh = bis_posix_konsole_vorher;
    roh.c_iflag &= ~(tcflag_t)(BRKINT | ICRNL | INLCR | IGNCR | INPCK | ISTRIP | IXON);
    roh.c_cflag |= CS8;
    roh.c_lflag &= ~(tcflag_t)(ECHO | ICANON | IEXTEN | ISIG);
    roh.c_cc[VMIN] = 1;
    roh.c_cc[VTIME] = 0;
    if (tcsetattr(STDIN_FILENO, TCSADRAIN, &roh) != 0)
    {
        return false;
    }
    struct sigaction geändert;
    memset(&geändert, 0, sizeof(geändert));
    geändert.sa_handler = bis_posix_fenster_geändert;
    sigemptyset(&geändert.sa_mask);
    sigaction(SIGWINCH, &geändert, &bis_posix_fenster_vorher);
    bis_posix_konsole_ist_roh = true;
    return true;
}

g64
bis_bs_konsole_tasten_lesen(char* puffer, g64 größe, g32 millisekunden)
{
    struct pollfd warte = { .fd = STDIN_FILENO, .events = POLLIN };
    int n = poll(&warte, 1, millisekunden < 0 ? -1 : (int)millisekunden);
    if (n <= 0)
    {
        return n == 0 || errno == EINTR ? 0 : -1;
    }
    ssize_t gelesen = read(STDIN_FILENO, puffer, (size_t)größe);
    if (gelesen < 0 && errno == EINTR)
    {
        return 0;
    }
    return gelesen > 0 ? (g64)gelesen : -1;
}

w32
bis_bs_konsole_größe(g32* spalten, g32* zeilen)
{
    struct winsize w;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &w) != 0 || w.ws_col == 0 || w.ws_row == 0)
    {
        return false;
    }
    *spalten = w.ws_col;
    *zeilen = w.ws_row;
    return true;
}

w32
bis_bs_erweiterungen_verzeichnis(char* ziel, g64 ziel_größe)
{
    // Relative Pfade in XDG_DATA_HOME sind laut XDG-Spezifikation zu ignorieren
    const char* basis = getenv("XDG_DATA_HOME");
    const char* unterordner = "";
    if (basis == NULL || basis[0] != '/')
    {
        basis = getenv("HOME");
        unterordner = "/.local/share";
    }
    if (ziel == NULL || ziel_größe <= 1 || basis == NULL || basis[0] != '/')
    {
        return false;
    }
    int n = snprintf(ziel, (size_t)ziel_größe, "%s%s/sss/erweiterungen", basis, unterordner);
    return n > 0 && (g64)n < ziel_größe;
}

_Static_assert(sizeof(pthread_t) <= sizeof(((BIS_faden_t*)0)->roh), "BIS_faden_t roh zu klein");
_Static_assert(sizeof(pthread_mutex_t) <= sizeof(((BIS_sperre_t*)0)->roh), "BIS_sperre_t roh zu klein");
_Static_assert(sizeof(pthread_rwlock_t) <= sizeof(((BIS_rw_sperre_t*)0)->roh), "BIS_rw_sperre_t roh zu klein");
_Static_assert(sizeof(pthread_cond_t) <= sizeof(((BIS_bedingung_t*)0)->roh), "BIS_bedingung_t roh zu klein");

static void*
bis_posix_faden_einstieg(void* parameter)
{
    BIS_faden_t* faden = (BIS_faden_t*)parameter;
    if (faden != NULL && faden->funktion != NULL)
    {
        faden->funktion(faden->kontext);
    }
    return NULL;
}

void
bis_bs_schlafen_ms(n32 millisekunden)
{
    struct timespec t = { (time_t)(millisekunden / 1000), (long)(millisekunden % 1000) * 1000000L };
    nanosleep(&t, NULL);
}

void
bis_bs_takt_init(BIS_takt_t* takt)
{
    takt->uhr = NULL;
}

void
bis_bs_takt_warten(BIS_takt_t* takt, n32 mikrosekunden)
{
    (void)takt;
    struct timespec t = { (time_t)(mikrosekunden / 1000000U), (long)(mikrosekunden % 1000000U) * 1000L };
    nanosleep(&t, NULL);
}

void
bis_bs_takt_zerstören(BIS_takt_t* takt)
{
    (void)takt;
}

n32
bis_bs_cpu_kerne(void)
{
#if defined(__linux__)
    // sched_getaffinity selbst gibt es nur mit _GNU_SOURCE
    n64 erlaubt[128] = {0}; // 8192 Kerne, mehr kennt Linux nicht
    n32 erg = 0;
    if (syscall(SYS_sched_getaffinity, 0, sizeof(erlaubt), erlaubt) > 0)
    {
        for (size_t i = 0; i < sizeof(erlaubt) / sizeof(erlaubt[0]); ++i)
        {
            erg += (n32)__builtin_popcountll(erlaubt[i]);
        }
    }
    if (erg > 0)
    {
        return erg;
    }
#endif
    long n = sysconf(_SC_NPROCESSORS_ONLN);
    return n > 0 ? (n32)n : 1U;
}

w32
bis_bs_faden_starten(BIS_faden_t* faden, BIS_faden_fn funktion, void* kontext)
{
    if (faden == NULL || funktion == NULL)
    {
        return false;
    }

    memset(faden, 0, sizeof(BIS_faden_t));
    faden->funktion = funktion;
    faden->kontext = kontext;

    pthread_t pt;
    if (pthread_create(&pt, NULL, bis_posix_faden_einstieg, faden) != 0)
    {
        return false;
    }

    memcpy(faden->roh, &pt, sizeof(pthread_t));
    faden->gültig = true;
    return true;
}

w32
bis_bs_faden_warten(BIS_faden_t* faden)
{
    if (faden == NULL || !faden->gültig)
    {
        return false;
    }

    pthread_t pt;
    memcpy(&pt, faden->roh, sizeof(pthread_t));
    int rc = pthread_join(pt, NULL);
    faden->gültig = false;
    memset(faden->roh, 0, sizeof(faden->roh));
    return rc == 0;
}

void
bis_bs_sperre_init(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_mutex_init((pthread_mutex_t*)(void*)sperre->roh, NULL);
}

void
bis_bs_sperre_zerstören(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_mutex_destroy((pthread_mutex_t*)(void*)sperre->roh);
}

void
bis_bs_sperre_sperren(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_mutex_lock((pthread_mutex_t*)(void*)sperre->roh);
}

void
bis_bs_sperre_entsperren(BIS_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_mutex_unlock((pthread_mutex_t*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_init(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_rwlock_init((pthread_rwlock_t*)(void*)sperre->roh, NULL);
}

void
bis_bs_rw_sperre_zerstören(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_rwlock_destroy((pthread_rwlock_t*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_lesen_sperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_rwlock_rdlock((pthread_rwlock_t*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_lesen_entsperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_rwlock_unlock((pthread_rwlock_t*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_schreiben_sperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_rwlock_wrlock((pthread_rwlock_t*)(void*)sperre->roh);
}

void
bis_bs_rw_sperre_schreiben_entsperren(BIS_rw_sperre_t* sperre)
{
    if (sperre == NULL)
    {
        return;
    }
    pthread_rwlock_unlock((pthread_rwlock_t*)(void*)sperre->roh);
}

void
bis_bs_bedingung_init(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    pthread_cond_init((pthread_cond_t*)(void*)bedingung->roh, NULL);
}

void
bis_bs_bedingung_zerstören(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    pthread_cond_destroy((pthread_cond_t*)(void*)bedingung->roh);
}

void
bis_bs_bedingung_warten(BIS_bedingung_t* bedingung, BIS_sperre_t* sperre)
{
    if (bedingung == NULL || sperre == NULL)
    {
        return;
    }
    pthread_cond_wait(
        (pthread_cond_t*)(void*)bedingung->roh,
        (pthread_mutex_t*)(void*)sperre->roh);
}

void
bis_bs_bedingung_wecken_einen(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    pthread_cond_signal((pthread_cond_t*)(void*)bedingung->roh);
}

void
bis_bs_bedingung_wecken_alle(BIS_bedingung_t* bedingung)
{
    if (bedingung == NULL)
    {
        return;
    }
    pthread_cond_broadcast((pthread_cond_t*)(void*)bedingung->roh);
}

BIS_BETRIEBSSYSTEM_PROZESS_AUSFÜHREN(bis_betriebssystem_prozess_ausführen)
{
    if (argumente == NULL || anzahl <= 0 || argumente[0] == NULL || argumente[0][0] == '\0')
    {
        return false;
    }
    if (ausgabe_puffer != NULL && ausgabe_größe > 0)
    {
        ausgabe_puffer[0] = '\0';
    }
    if (ausgabe_länge_erg != NULL)
    {
        *ausgabe_länge_erg = 0;
    }

    w32 erfassen = (ausgabe_puffer != NULL && ausgabe_größe > 0);
    int rohr[2] = { -1, -1 };
    if (erfassen)
    {
        if (pipe(rohr) != 0)
        {
            return false;
        }
        // Nicht an Prozesse vererben, die andere Fäden gleichzeitig starten: das Lesen endete erst mit ihnen.
        // `dup2` im Kind hebt das für dessen eigene Ausgabe auf
        fcntl(rohr[0], F_SETFD, FD_CLOEXEC);
        fcntl(rohr[1], F_SETFD, FD_CLOEXEC);
    }

    char** argv_kopie = (char**)bis_betriebssystem_speicher_anfordern((g64)(anzahl + 1) * (g64)sizeof(char*));
    if (argv_kopie == NULL)
    {
        if (erfassen)
        {
            close(rohr[0]);
            close(rohr[1]);
        }
        return false;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        argv_kopie[i] = (char*)(uintptr_t)(argumente[i] != NULL ? argumente[i] : "");
    }
    argv_kopie[anzahl] = NULL;

    pid_t pid = fork();
    if (pid < 0)
    {
        bis_betriebssystem_speicher_freigeben(argv_kopie);
        if (erfassen)
        {
            close(rohr[0]);
            close(rohr[1]);
        }
        return false;
    }

    if (pid == 0)
    {
        if (erfassen)
        {
            close(rohr[0]);
            dup2(rohr[1], STDOUT_FILENO);
            dup2(rohr[1], STDERR_FILENO);
            close(rohr[1]);
        }
        execvp(argv_kopie[0], argv_kopie);
        _exit(127);
    }

    bis_betriebssystem_speicher_freigeben(argv_kopie);

    g64 gesamt_gelesen = 0;
    if (erfassen)
    {
        close(rohr[1]);
        char tmp[1024];
        for (;;)
        {
            ssize_t n = read(rohr[0], tmp, sizeof(tmp));
            if (n < 0)
            {
                if (errno == EINTR)
                {
                    continue;
                }
                break;
            }
            if (n == 0)
            {
                break;
            }
            g64 kopierbar = ausgabe_größe - 1 - gesamt_gelesen;
            if (kopierbar > 0)
            {
                g64 k = (g64)n < kopierbar ? (g64)n : kopierbar;
                memcpy(ausgabe_puffer + gesamt_gelesen, tmp, (size_t)k);
                gesamt_gelesen += k;
            }
        }
        ausgabe_puffer[gesamt_gelesen] = '\0';
        close(rohr[0]);
    }

    int status = 0;
    while (waitpid(pid, &status, 0) < 0)
    {
        if (errno != EINTR)
        {
            return false;
        }
    }

    g32 exit_code = 1;
    if (WIFEXITED(status))
    {
        exit_code = (g32)WEXITSTATUS(status);
    }
    else if (WIFSIGNALED(status))
    {
        exit_code = 128 + (g32)WTERMSIG(status);
    }

    if (rückgabe_code_erg != NULL)
    {
        *rückgabe_code_erg = exit_code;
    }
    if (ausgabe_länge_erg != NULL)
    {
        *ausgabe_länge_erg = gesamt_gelesen;
    }
    return true;
}

void*
bis_bs_bibliothek_laden(const char* pfad)
{
    return dlopen(pfad, RTLD_NOW | RTLD_LOCAL);
}

void*
bis_bs_bibliothek_laden_genau(const char* pfad)
{
    return bis_bs_bibliothek_laden(pfad);
}

void*
bis_bs_bibliothek_symbol(void* bibliothek, const char* name)
{
    return bibliothek != NULL ? dlsym(bibliothek, name) : NULL;
}

void
bis_bs_bibliothek_schließen(void* bibliothek)
{
    if (bibliothek != NULL)
    {
        dlclose(bibliothek);
    }
}

void*
bis_bs_code_anlegen(const n8* code, g64 größe)
{
    // Eigene, seitenbündige Abbildung: mprotect verlangt den Seitenanfang
    void* erg = mmap(NULL, (size_t)größe, PROT_READ | PROT_WRITE, MAP_PRIVATE | BIS_POSIX_MAP_ANON, -1, 0);
    if (erg == MAP_FAILED)
    {
        return NULL;
    }
    memcpy(erg, code, (size_t)größe);
    if (mprotect(erg, (size_t)größe, PROT_READ | PROT_EXEC) != 0)
    {
        munmap(erg, (size_t)größe);
        return NULL;
    }
    return erg;
}

void
bis_bs_code_freigeben(void* code, g64 größe)
{
    if (code != NULL)
    {
        munmap(code, (size_t)größe);
    }
}

void*
bis_bs_code_bereich_anlegen(g64 größe)
{
    void* erg = mmap(NULL, (size_t)größe, PROT_NONE, MAP_PRIVATE | BIS_POSIX_MAP_ANON, -1, 0);
    return erg == MAP_FAILED ? NULL : erg;
}

w32
bis_bs_code_bereich_schreiben(void* bereich, g64 versatz, const n8* code, g64 größe)
{
    // mprotect verlangt den Seitenanfang
    g64 seite = (g64)sysconf(_SC_PAGESIZE);
    g64 anfang = versatz - versatz % seite;
    n8* seiten = (n8*)bereich + anfang;
    size_t länge = (size_t)(versatz + größe - anfang);
    if (mprotect(seiten, länge, PROT_READ | PROT_WRITE) != 0)
    {
        return false;
    }
    memcpy((n8*)bereich + versatz, code, (size_t)größe);
    return mprotect(seiten, länge, PROT_READ | PROT_EXEC) == 0;
}

void
bis_bs_code_bereich_freigeben(void* bereich, g64 größe)
{
    if (bereich != NULL)
    {
        munmap(bereich, (size_t)größe);
    }
}

#if !defined(MAP_NORESERVE)
#define MAP_NORESERVE 0
#endif

void*
bis_bs_bereich_reservieren(n64 größe)
{
    void* erg = mmap(
        NULL, (size_t)größe, PROT_READ | PROT_WRITE, MAP_PRIVATE | BIS_POSIX_MAP_ANON | MAP_NORESERVE, -1, 0);
    if (erg == MAP_FAILED)
    {
        return NULL;
    }
#if defined(MADV_NOHUGEPAGE)
    // Eine große Seite belegte 2 MiB für jeden, der ein paar Bytes davon benutzt
    (void)madvise(erg, (size_t)größe, MADV_NOHUGEPAGE);
#endif
    return erg;
}

w32
bis_bs_bereich_belegen(void* anfang, n64 größe)
{
    (void)anfang;
    (void)größe;
    return true;
}

void
bis_bs_bereich_freigeben(void* bereich, n64 größe)
{
    if (bereich != NULL)
    {
        munmap(bereich, (size_t)größe);
    }
}

w32
bis_bs_speicher_lesen(const void* quelle, void* ziel, g64 größe)
{
    // write() meldet unlesbaren Speicher als Fehler, statt ein Signal auszulösen
    int enden[2];
    if (größe < 0 || pipe(enden) != 0)
    {
        return false;
    }
    w32 erg = true;
    for (g64 pos = 0; erg && pos < größe;)
    {
        size_t teil = größe - pos < 4096 ? (size_t)(größe - pos) : 4096;
        ssize_t n = write(enden[1], (const n8*)quelle + pos, teil);
        erg = n > 0 && read(enden[0], (n8*)ziel + pos, (size_t)n) == n;
        pos += n > 0 ? n : 0;
    }
    close(enden[0]);
    close(enden[1]);
    return erg;
}

w32
bis_bs_leitungen_trennen(FILE** ein, FILE** aus, FILE** programm, FILE** eingabe, FILE** einwurf)
{
    fflush(stdout);
    fflush(stderr);
    int enden[2];
    int ein_fd = dup(STDIN_FILENO);
    int aus_fd = dup(STDOUT_FILENO);
    int ein_enden[2];
    if (ein_fd < 0 || aus_fd < 0 || pipe(ein_enden) != 0 || pipe(enden) != 0)
    {
        return false;
    }
    // Kindprozesse des Programms erben nur dessen eigene Kanäle
    (void)fcntl(ein_fd, F_SETFD, FD_CLOEXEC);
    (void)fcntl(aus_fd, F_SETFD, FD_CLOEXEC);
    (void)fcntl(enden[0], F_SETFD, FD_CLOEXEC);
    (void)fcntl(ein_enden[1], F_SETFD, FD_CLOEXEC);
    if (dup2(ein_enden[0], STDIN_FILENO) < 0 || dup2(enden[1], STDOUT_FILENO) < 0 || dup2(enden[1], STDERR_FILENO) < 0)
    {
        return false;
    }
    close(ein_enden[0]);
    (void)fcntl(enden[1], F_SETFD, FD_CLOEXEC);
    *ein = fdopen(ein_fd, "rb");
    *aus = fdopen(aus_fd, "wb");
    *programm = fdopen(enden[0], "rb");
    *eingabe = fdopen(ein_enden[1], "wb");
    *einwurf = fdopen(enden[1], "wb");
    return *ein != NULL && *aus != NULL && *programm != NULL && *eingabe != NULL && *einwurf != NULL;
}

w32
bis_bs_eingabe_aus_datei(const char* pfad)
{
    int datei = open(pfad, O_RDONLY);
    struct stat st;
    w32 erg = datei >= 0 && fstat(datei, &st) == 0 && !S_ISDIR(st.st_mode) && dup2(datei, STDIN_FILENO) == 0;
    if (datei > 0)
    {
        close(datei);
    }
    return erg;
}

void
bis_bs_prozess_abbrechen(int code)
{
    _Exit(code);
}

void
bis_bs_leitungen_programm_schließen(void)
{
    fflush(stdout);
    fflush(stderr);
    int leer = open("/dev/null", O_WRONLY);
    if (leer >= 0)
    {
        (void)dup2(leer, STDOUT_FILENO);
        (void)dup2(leer, STDERR_FILENO);
        close(leer);
    }
}

g64
bis_bs_leitung_lesen(FILE* leitung, char* puffer, g64 größe)
{
    ssize_t n;
    do
    {
        n = read(fileno(leitung), puffer, (size_t)größe);
    } while (n < 0 && errno == EINTR);
    return n > 0 ? (g64)n : 0;
}

w32
bis_bs_leitung_schreiben(FILE* leitung, const char* daten, g64 größe)
{
    // Schließt das Programm seine Eingabe, soll SIGPIPE nicht den ganzen Prozess beenden
    sigset_t menge;
    sigset_t vorher;
    sigemptyset(&menge);
    sigaddset(&menge, SIGPIPE);
    pthread_sigmask(SIG_BLOCK, &menge, &vorher);
    w32 erg = true;
    while (erg && größe > 0)
    {
        ssize_t n = write(fileno(leitung), daten, (size_t)größe);
        if (n > 0)
        {
            daten += n;
            größe -= n;
        }
        else if (errno == EPIPE)
        {
            int signal_nummer = 0;
            (void)sigwait(&menge, &signal_nummer); // es steht an und käme sonst nach
            erg = false;
        }
        else
        {
            erg = errno == EINTR;
        }
    }
    pthread_sigmask(SIG_SETMASK, &vorher, NULL);
    return erg;
}

w32
bis_bs_hat_fäden(void)
{
    return true;
}

w32
bis_bs_hat_verknüpfungen(void)
{
    return true;
}

w32
bis_bs_verzeichnis_anlegen(const char* pfad)
{
    struct stat art;
    return pfad != NULL && (mkdir(pfad, 0777) == 0 || (errno == EEXIST && stat(pfad, &art) == 0 && S_ISDIR(art.st_mode)));
}

w32
bis_bs_verzeichnis_löschen(const char* pfad)
{
    return pfad != NULL && rmdir(pfad) == 0;
}

w32
bis_bs_verzeichnis_auflisten(const char* pfad, BIS_Verzeichnis_Besuch* besuchen, void* kontext)
{
    if (pfad == NULL || pfad[0] == '\0' || besuchen == NULL)
    {
        return false;
    }

    DIR* verzeichnis = opendir(pfad);
    if (verzeichnis == NULL)
    {
        return false;
    }

    for (struct dirent* eintrag = readdir(verzeichnis); eintrag != NULL; eintrag = readdir(verzeichnis))
    {
        const char* name = eintrag->d_name;
        if (strcmp(name, ".") == 0 || strcmp(name, "..") == 0)
        {
            continue;
        }
        char voll[4096];
        struct stat info;
        int n = snprintf(voll, sizeof(voll), "%s/%s", pfad, name);
        if (n <= 0 || n >= (int)sizeof(voll) || lstat(voll, &info) != 0)
        {
            continue;
        }
        besuchen(name, S_ISDIR(info.st_mode) ? true : false, kontext);
    }

    closedir(verzeichnis);
    return true;
}
