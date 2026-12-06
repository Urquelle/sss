#include "bis/bs.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(bis_betriebssystem_speicher_anfordern)
{
    if (größe <= 0)
    {
        return NULL;
    }

    void* erg = calloc(1, (size_t)größe);
    return erg;
}

BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(bis_betriebssystem_speicher_freigeben)
{
    if (zgr != NULL)
    {
        free(zgr);
    }
}

BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(bis_betriebssystem_datei_einlesen)
{
    if (erg == NULL || dateiname.daten == NULL || dateiname.größe <= 0)
    {
        return false;
    }

    char* pfad = (char*)bis_betriebssystem_speicher_anfordern(dateiname.größe + 1);
    if (pfad == NULL)
    {
        return false;
    }

    memcpy(pfad, dateiname.daten, (size_t)dateiname.größe);
    pfad[dateiname.größe] = '\0';

    FILE* datei = fopen(pfad, "rb");
    bis_betriebssystem_speicher_freigeben(pfad);

    if (datei == NULL)
    {
        return false;
    }

    if (fseek(datei, 0, SEEK_END) != 0)
    {
        fclose(datei);
        return false;
    }

    long größe = ftell(datei);
    if (größe < 0)
    {
        fclose(datei);
        return false;
    }

    if (fseek(datei, 0, SEEK_SET) != 0)
    {
        fclose(datei);
        return false;
    }

    erg->größe = (g64)größe;

    size_t inhalt_größe = (size_t)erg->größe;
    char* inhalt = (char*)bis_betriebssystem_speicher_anfordern((g64)inhalt_größe + 1);
    if (inhalt == NULL)
    {
        fclose(datei);
        return false;
    }

    size_t gesamt_gelesen = 0;
    while (gesamt_gelesen < inhalt_größe)
    {
        size_t gelesen = fread(inhalt + gesamt_gelesen, 1, inhalt_größe - gesamt_gelesen, datei);
        if (gelesen == 0)
        {
            bis_betriebssystem_speicher_freigeben(inhalt);
            fclose(datei);
            return false;
        }
        gesamt_gelesen += gelesen;
    }

    inhalt[inhalt_größe] = '\0';
    fclose(datei);

    erg->name = dateiname;
    erg->inhalt.daten = inhalt;
    erg->inhalt.größe = erg->größe;
    erg->inhalt.länge = bis_text_länge(erg->inhalt);
    erg->ist_besitzer = true;

    return true;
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
