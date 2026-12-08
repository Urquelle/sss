#include "bis/bs.h"

#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/wait.h>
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

static char*
bis_posix_pfad_kopieren(BIS_text_t dateiname)
{
    if (dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return NULL;
    }

    char* pfad = (char*)bis_betriebssystem_speicher_anfordern(dateiname.größe + 1);
    if (pfad == NULL)
    {
        return NULL;
    }

    memcpy(pfad, dateiname.daten, (size_t)dateiname.größe);
    pfad[dateiname.größe] = '\0';
    return pfad;
}

BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(bis_betriebssystem_datei_einlesen)
{
    if (erg == NULL || dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    char* pfad = bis_posix_pfad_kopieren(dateiname);
    if (pfad == NULL)
    {
        return false;
    }

    int fd = open(pfad, O_RDONLY);
    bis_betriebssystem_speicher_freigeben(pfad);

    if (fd < 0)
    {
        return false;
    }

    struct stat st;
    if (fstat(fd, &st) != 0 || S_ISDIR(st.st_mode) || st.st_size < 0)
    {
        close(fd);
        return false;
    }

    g64 datei_größe = (g64)st.st_size;
    size_t inhalt_größe = (size_t)datei_größe;
    char* inhalt = (char*)bis_betriebssystem_speicher_anfordern(datei_größe + 1);
    if (inhalt == NULL)
    {
        close(fd);
        return false;
    }

    size_t gesamt_gelesen = 0;
    while (gesamt_gelesen < inhalt_größe)
    {
        ssize_t gelesen = read(fd, inhalt + gesamt_gelesen, inhalt_größe - gesamt_gelesen);
        if (gelesen < 0)
        {
            if (errno == EINTR)
            {
                continue;
            }
            bis_betriebssystem_speicher_freigeben(inhalt);
            close(fd);
            return false;
        }
        if (gelesen == 0)
        {
            break;
        }
        gesamt_gelesen += (size_t)gelesen;
    }

    close(fd);

    inhalt[gesamt_gelesen] = '\0';

    erg->name = dateiname;
    erg->größe = (g64)gesamt_gelesen;
    erg->inhalt.daten = inhalt;
    erg->inhalt.größe = (g64)gesamt_gelesen;
    erg->inhalt.länge = bis_text_länge(erg->inhalt);
    erg->ist_besitzer = true;

    return true;
}

BIS_BETRIEBSSYSTEM_DATEI_SCHREIBEN(bis_betriebssystem_datei_schreiben)
{
    if (dateiname.daten == NULL || dateiname.größe <= 0 || inhalt.größe < 0)
    {
        return false;
    }
    if (inhalt.größe > 0 && inhalt.daten == NULL)
    {
        return false;
    }

    char* pfad = bis_posix_pfad_kopieren(dateiname);
    if (pfad == NULL)
    {
        return false;
    }

    int fd = open(pfad, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    bis_betriebssystem_speicher_freigeben(pfad);

    if (fd < 0)
    {
        return false;
    }

    size_t ziel_größe = (size_t)inhalt.größe;
    size_t gesamt_geschrieben = 0;
    while (gesamt_geschrieben < ziel_größe)
    {
        ssize_t geschrieben = write(
            fd,
            inhalt.daten + gesamt_geschrieben,
            ziel_größe - gesamt_geschrieben);
        if (geschrieben < 0)
        {
            if (errno == EINTR)
            {
                continue;
            }
            close(fd);
            return false;
        }
        gesamt_geschrieben += (size_t)geschrieben;
    }

    if (close(fd) != 0)
    {
        return false;
    }

    return true;
}

BIS_BETRIEBSSYSTEM_DATEI_EXISTIERT(bis_betriebssystem_datei_existiert)
{
    char* pfad = bis_posix_pfad_kopieren(dateiname);
    if (pfad == NULL)
    {
        return false;
    }

    struct stat st;
    int rc = stat(pfad, &st);
    bis_betriebssystem_speicher_freigeben(pfad);

    if (rc != 0)
    {
        return false;
    }

    return !S_ISDIR(st.st_mode);
}

BIS_BETRIEBSSYSTEM_DATEI_LÖSCHEN(bis_betriebssystem_datei_löschen)
{
    char* pfad = bis_posix_pfad_kopieren(dateiname);
    if (pfad == NULL)
    {
        return false;
    }

    int rc = unlink(pfad);
    bis_betriebssystem_speicher_freigeben(pfad);

    return rc == 0;
}

BIS_BETRIEBSSYSTEM_KONSOLE_INIT(bis_betriebssystem_konsole_init)
{
    // POSIX-Terminals arbeiten standardmaessig in UTF-8; keine Sonder-Init noetig.
}

BIS_BETRIEBSSYSTEM_KONSOLE_IST_TERMINAL(bis_betriebssystem_konsole_ist_terminal)
{
    if (kanal == BIS_KONSOLE_EINGABE)
    {
        return isatty(STDIN_FILENO) != 0;
    }
    if (kanal == BIS_KONSOLE_AUSGABE)
    {
        return isatty(STDOUT_FILENO) != 0;
    }
    if (kanal == BIS_KONSOLE_FEHLER)
    {
        return isatty(STDERR_FILENO) != 0;
    }
    return false;
}

BIS_BETRIEBSSYSTEM_KONSOLE_SCHREIBEN(bis_betriebssystem_konsole_schreiben)
{
    if (text.größe < 0 || (text.größe > 0 && text.daten == NULL))
    {
        return false;
    }

    FILE* ziel = NULL;
    if (kanal == BIS_KONSOLE_AUSGABE)
    {
        ziel = stdout;
    }
    else if (kanal == BIS_KONSOLE_FEHLER)
    {
        ziel = stderr;
    }
    else
    {
        return false;
    }

    if (text.größe == 0)
    {
        return true;
    }

    size_t geschrieben = fwrite(text.daten, 1, (size_t)text.größe, ziel);
    return geschrieben == (size_t)text.größe;
}

BIS_BETRIEBSSYSTEM_KONSOLE_ZEILE_LESEN(bis_betriebssystem_konsole_zeile_lesen)
{
    if (puffer == NULL || puffer_größe <= 1)
    {
        return false;
    }

    int max_zeichen = puffer_größe > 0x7FFFFFFF ? 0x7FFFFFFF : (int)puffer_größe;
    if (fgets(puffer, max_zeichen, stdin) == NULL)
    {
        puffer[0] = '\0';
        if (länge_erg != NULL)
        {
            *länge_erg = 0;
        }
        return false;
    }

    if (länge_erg != NULL)
    {
        *länge_erg = (g64)strlen(puffer);
    }
    return true;
}

BIS_BETRIEBSSYSTEM_ZEIT_NS(bis_betriebssystem_zeit_ns)
{
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0)
    {
        return 0;
    }

    return (n64)ts.tv_sec * 1000000000ULL + (n64)ts.tv_nsec;
}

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
bis_bs_arbeitsverzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    return getcwd(ziel, (size_t)ziel_größe) != NULL;
}

void
bis_bs_konsole_binär_modus(void)
{
    // POSIX unterscheidet nicht zwischen Text- und Binärmodus auf stdin/stdout.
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

n32
bis_bs_cpu_kerne(void)
{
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

void
bis_bs_argumente_utf8(int* argc, char*** argv)
{
    // POSIX übergibt die Argumente bereits in der Kodierung des Systems (UTF-8)
    (void)argc;
    (void)argv;
}

void*
bis_bs_bibliothek_laden(const char* pfad)
{
    return dlopen(pfad, RTLD_NOW | RTLD_LOCAL);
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
