// Datei-, Konsolen- und Zeitfunktionen, die POSIX und WASI gemeinsam haben.
// Wird von bs_posix.c und bs_wasm.c eingebunden; die Speicherfunktionen kommen von dort.
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(bis_betriebssystem_speicher_anfordern);
BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(bis_betriebssystem_speicher_freigeben);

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

w32
bis_bs_datei_größe(BIS_text_t dateiname, g64* größe_erg)
{
    if (größe_erg == NULL)
    {
        return false;
    }

    char* pfad = bis_posix_pfad_kopieren(dateiname);
    if (pfad == NULL)
    {
        return false;
    }

    struct stat st;
    int rc = stat(pfad, &st);
    bis_betriebssystem_speicher_freigeben(pfad);

    if (rc != 0 || S_ISDIR(st.st_mode) || st.st_size < 0)
    {
        return false;
    }

    *größe_erg = (g64)st.st_size;
    return true;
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

void
bis_bs_argumente_utf8(int* argc, char*** argv)
{
    // POSIX übergibt die Argumente bereits in der Kodierung des Systems (UTF-8)
    (void)argc;
    (void)argv;
}
