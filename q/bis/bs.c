#include "bis/bs.h"

#include <string.h>

#if defined(WIN32) || defined(_WIN32)
#include "bis/bs_win32.c"
#elif defined(__wasm__)
#include "bis/bs_wasm.c"
#else
#include "bis/bs_posix.c"
#endif

BIS_datei_t
bis_datei(BIS_text_t name, g64 größe, BIS_text_t inhalt)
{
    BIS_datei_t erg = {
        .name = name,
        .größe = größe,
        .inhalt = inhalt,
        .ist_besitzer = false,
    };

    return erg;
}

void
bis_bs_datei_freigeben(BIS_betriebssystem_t* bs, BIS_datei_t* datei)
{
    if (datei == NULL)
    {
        return;
    }

    if (datei->ist_besitzer && datei->inhalt.daten != NULL && bs != NULL && bs->Freigeben != NULL)
    {
        bs->Freigeben(datei->inhalt.daten);
    }

    datei->inhalt.daten = NULL;
    datei->inhalt.größe = 0;
    datei->inhalt.länge = 0;
    datei->größe = 0;
    datei->ist_besitzer = false;
}

w32
bis_bs_datei_schreiben(BIS_betriebssystem_t* bs, BIS_text_t dateiname, BIS_text_t inhalt)
{
    if (bs == NULL || bs->DateiSchreiben == NULL)
    {
        return false;
    }

    return bs->DateiSchreiben(dateiname, inhalt);
}

w32
bis_bs_datei_existiert(BIS_betriebssystem_t* bs, BIS_text_t dateiname)
{
    if (bs == NULL || bs->DateiExistiert == NULL)
    {
        return false;
    }

    return bs->DateiExistiert(dateiname);
}

w32
bis_bs_datei_löschen(BIS_betriebssystem_t* bs, BIS_text_t dateiname)
{
    if (bs == NULL || bs->DateiLöschen == NULL)
    {
        return false;
    }

    return bs->DateiLöschen(dateiname);
}

void
bis_bs_konsole_init(BIS_betriebssystem_t* bs)
{
    if (bs != NULL && bs->KonsoleInit != NULL)
    {
        bs->KonsoleInit();
        return;
    }

    bis_betriebssystem_konsole_init();
}

w32
bis_bs_konsole_ist_terminal(BIS_betriebssystem_t* bs, BIS_konsole_kanal_t kanal)
{
    if (bs != NULL && bs->KonsoleIstTerminal != NULL)
    {
        return bs->KonsoleIstTerminal(kanal);
    }

    return bis_betriebssystem_konsole_ist_terminal(kanal);
}

w32
bis_bs_konsole_schreiben(BIS_betriebssystem_t* bs, BIS_konsole_kanal_t kanal, BIS_text_t text)
{
    if (bs != NULL && bs->KonsoleSchreiben != NULL)
    {
        return bs->KonsoleSchreiben(kanal, text);
    }

    return bis_betriebssystem_konsole_schreiben(kanal, text);
}

w32
bis_bs_konsole_zeile_lesen(BIS_betriebssystem_t* bs, char* puffer, g64 puffer_größe, g64* länge_erg)
{
    if (bs != NULL && bs->KonsoleZeileLesen != NULL)
    {
        return bs->KonsoleZeileLesen(puffer, puffer_größe, länge_erg);
    }

    return bis_betriebssystem_konsole_zeile_lesen(puffer, puffer_größe, länge_erg);
}

n64
bis_bs_zeit_ns(BIS_betriebssystem_t* bs)
{
    if (bs != NULL && bs->ZeitNs != NULL)
    {
        return bs->ZeitNs();
    }

    return bis_betriebssystem_zeit_ns();
}

d64
bis_bs_zeit_differenz_s(n64 start_ns, n64 ende_ns)
{
    if (ende_ns <= start_ns)
    {
        return 0.0;
    }

    return (d64)(ende_ns - start_ns) / 1000000000.0;
}

d64
bis_bs_zeit_differenz_ms(n64 start_ns, n64 ende_ns)
{
    if (ende_ns <= start_ns)
    {
        return 0.0;
    }

    return (d64)(ende_ns - start_ns) / 1000000.0;
}

d64
bis_bs_zeit_differenz_us(n64 start_ns, n64 ende_ns)
{
    if (ende_ns <= start_ns)
    {
        return 0.0;
    }

    return (d64)(ende_ns - start_ns) / 1000.0;
}

w32
bis_bs_prozess_ausführen(
    BIS_betriebssystem_t* bs,
    const char* const* argumente,
    g32 anzahl,
    g32* rückgabe_code_erg,
    char* ausgabe_puffer,
    g64 ausgabe_größe,
    g64* ausgabe_länge_erg)
{
    if (bs != NULL && bs->ProzessAusführen != NULL)
    {
        return bs->ProzessAusführen(
            argumente, anzahl, rückgabe_code_erg, ausgabe_puffer, ausgabe_größe, ausgabe_länge_erg);
    }

    return bis_betriebssystem_prozess_ausführen(
        argumente, anzahl, rückgabe_code_erg, ausgabe_puffer, ausgabe_größe, ausgabe_länge_erg);
}

w32
bis_bs_pfad_ist_trenner(char z)
{
    return z == '/' || z == '\\';
}

w32
bis_bs_pfad_ist_absolut(BIS_text_t pfad)
{
    if (pfad.daten == NULL || pfad.größe <= 0)
    {
        return false;
    }

    if (bis_bs_pfad_ist_trenner(pfad.daten[0]))
    {
        return true;
    }

    if (pfad.größe >= 2 &&
        ((pfad.daten[0] >= 'A' && pfad.daten[0] <= 'Z') ||
         (pfad.daten[0] >= 'a' && pfad.daten[0] <= 'z')) &&
        pfad.daten[1] == ':')
    {
        return true;
    }

    return false;
}

BIS_text_t
bis_bs_pfad_verzeichnis(BIS_text_t pfad)
{
    if (pfad.daten == NULL || pfad.größe <= 0)
    {
        return bis_text("");
    }

    g32 letzter_trenner = -1;
    for (g32 i = 0; i < pfad.größe; ++i)
    {
        if (bis_bs_pfad_ist_trenner(pfad.daten[i]))
        {
            letzter_trenner = i;
        }
    }

    if (letzter_trenner < 0)
    {
        return bis_text("");
    }

    BIS_text_t erg = {
        .daten = pfad.daten,
        .größe = letzter_trenner + 1,
        .länge = 0,
    };
    erg.länge = bis_text_länge(erg);
    return erg;
}

BIS_text_t
bis_bs_pfad_dateiname(BIS_text_t pfad)
{
    if (pfad.daten == NULL || pfad.größe <= 0)
    {
        return bis_text("");
    }

    g32 letzter_trenner = -1;
    for (g32 i = 0; i < pfad.größe; ++i)
    {
        if (bis_bs_pfad_ist_trenner(pfad.daten[i]))
        {
            letzter_trenner = i;
        }
    }

    g32 start = letzter_trenner + 1;
    if (start >= pfad.größe)
    {
        return bis_text("");
    }

    BIS_text_t erg = {
        .daten = pfad.daten + start,
        .größe = pfad.größe - start,
        .länge = 0,
    };
    erg.länge = bis_text_länge(erg);
    return erg;
}

w32
bis_bs_pfad_normalisieren(BIS_text_t pfad, char* ziel, g64 ziel_größe, g64* länge_erg)
{
    if (ziel == NULL || ziel_größe <= 0)
    {
        return false;
    }

    if (pfad.daten == NULL || pfad.größe <= 0)
    {
        ziel[0] = '\0';
        if (länge_erg != NULL)
        {
            *länge_erg = 0;
        }
        return true;
    }

    g32 start = 0;
    char präfix[4] = {0};
    g32 präfix_länge = 0;
    w32 hat_wurzel = false;

    if (pfad.größe >= 2 &&
        ((pfad.daten[0] >= 'A' && pfad.daten[0] <= 'Z') ||
         (pfad.daten[0] >= 'a' && pfad.daten[0] <= 'z')) &&
        pfad.daten[1] == ':')
    {
        präfix[0] = pfad.daten[0];
        präfix[1] = ':';
        präfix_länge = 2;
        start = 2;
        if (start < pfad.größe && bis_bs_pfad_ist_trenner(pfad.daten[start]))
        {
            präfix[2] = '/';
            präfix_länge = 3;
            hat_wurzel = true;
            while (start < pfad.größe && bis_bs_pfad_ist_trenner(pfad.daten[start]))
            {
                start += 1;
            }
        }
    }
    else if (bis_bs_pfad_ist_trenner(pfad.daten[0]))
    {
        präfix[0] = '/';
        präfix_länge = 1;
        hat_wurzel = true;
        while (start < pfad.größe && bis_bs_pfad_ist_trenner(pfad.daten[start]))
        {
            start += 1;
        }
    }

    if ((g64)präfix_länge >= ziel_größe)
    {
        return false;
    }

    g64 pos = 0;
    if (präfix_länge > 0)
    {
        memcpy(ziel, präfix, (size_t)präfix_länge);
        pos = präfix_länge;
    }
    g64 seg_min = pos;

    g32 i = start;
    while (i < pfad.größe)
    {
        while (i < pfad.größe && bis_bs_pfad_ist_trenner(pfad.daten[i]))
        {
            i += 1;
        }
        if (i >= pfad.größe)
        {
            break;
        }

        g32 seg_start = i;
        while (i < pfad.größe && !bis_bs_pfad_ist_trenner(pfad.daten[i]))
        {
            i += 1;
        }
        g32 seg_länge = i - seg_start;

        if (seg_länge == 1 && pfad.daten[seg_start] == '.')
        {
            continue;
        }

        if (seg_länge == 2 && pfad.daten[seg_start] == '.' && pfad.daten[seg_start + 1] == '.')
        {
            if (pos > seg_min)
            {
                g64 letzter_start = pos;
                while (letzter_start > seg_min && ziel[letzter_start - 1] != '/')
                {
                    letzter_start -= 1;
                }
                g64 letzte_länge = pos - letzter_start;
                w32 ist_eltern = (letzte_länge == 2 &&
                                  ziel[letzter_start] == '.' &&
                                  ziel[letzter_start + 1] == '.');
                if (!ist_eltern)
                {
                    pos = (letzter_start > seg_min) ? (letzter_start - 1) : seg_min;
                    continue;
                }
            }
            if (hat_wurzel)
            {
                continue;
            }
        }

        g64 benötigt = (pos > seg_min ? 1 : 0) + (g64)seg_länge;
        if (pos + benötigt >= ziel_größe)
        {
            return false;
        }

        if (pos > seg_min)
        {
            ziel[pos++] = '/';
        }
        memcpy(ziel + pos, pfad.daten + seg_start, (size_t)seg_länge);
        pos += seg_länge;
    }

    ziel[pos] = '\0';
    if (länge_erg != NULL)
    {
        *länge_erg = pos;
    }
    return true;
}

w32
bis_bs_pfad_auflösen(
    BIS_text_t basis_datei,
    BIS_text_t ziel_pfad,
    char* ziel,
    g64 ziel_größe,
    g64* länge_erg)
{
    if (ziel == NULL || ziel_größe <= 0)
    {
        return false;
    }

    if (ziel_pfad.daten == NULL || ziel_pfad.größe <= 0)
    {
        ziel[0] = '\0';
        if (länge_erg != NULL)
        {
            *länge_erg = 0;
        }
        return true;
    }

    if (bis_bs_pfad_ist_absolut(ziel_pfad))
    {
        return bis_bs_pfad_normalisieren(ziel_pfad, ziel, ziel_größe, länge_erg);
    }

    BIS_text_t verz = bis_bs_pfad_verzeichnis(basis_datei);
    if (verz.größe <= 0)
    {
        return bis_bs_pfad_normalisieren(ziel_pfad, ziel, ziel_größe, länge_erg);
    }

    g64 kombiniert_größe = (g64)verz.größe + (g64)ziel_pfad.größe;
    char* tmp = (char*)bis_betriebssystem_speicher_anfordern(kombiniert_größe + 1);
    if (tmp == NULL)
    {
        return false;
    }

    memcpy(tmp, verz.daten, (size_t)verz.größe);
    memcpy(tmp + verz.größe, ziel_pfad.daten, (size_t)ziel_pfad.größe);
    tmp[kombiniert_größe] = '\0';

    BIS_text_t kombiniert = {
        .daten = tmp,
        .größe = (g32)kombiniert_größe,
        .länge = 0,
    };

    w32 ok = bis_bs_pfad_normalisieren(kombiniert, ziel, ziel_größe, länge_erg);
    bis_betriebssystem_speicher_freigeben(tmp);
    return ok;
}

BIS_betriebssystem_t
bis_bs(void)
{
    BIS_betriebssystem_t erg = {
        .Anfordern = bis_betriebssystem_speicher_anfordern,
        .Freigeben = bis_betriebssystem_speicher_freigeben,
        .DateiEinlesen = bis_betriebssystem_datei_einlesen,
        .DateiSchreiben = bis_betriebssystem_datei_schreiben,
        .DateiExistiert = bis_betriebssystem_datei_existiert,
        .DateiLöschen = bis_betriebssystem_datei_löschen,
        .KonsoleInit = bis_betriebssystem_konsole_init,
        .KonsoleIstTerminal = bis_betriebssystem_konsole_ist_terminal,
        .KonsoleSchreiben = bis_betriebssystem_konsole_schreiben,
        .KonsoleZeileLesen = bis_betriebssystem_konsole_zeile_lesen,
        .ZeitNs = bis_betriebssystem_zeit_ns,
        .ProzessAusführen = bis_betriebssystem_prozess_ausführen,
    };

    return erg;
}
