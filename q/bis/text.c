#include "bis/text.h"

#include <string.h>

BIS_text_t
bis_text(char* text)
{
    BIS_text_t erg = {0};

    erg.daten = text;
    erg.größe = bis_text_größe(erg);
    erg.länge = bis_text_länge(erg);

    return erg;
}

g64
bis_text_größe(BIS_text_t text)
{
    return bis_text_char_größe(text.daten);
}

g64
bis_text_char_größe(char* text)
{
    char* z = text;
    g64 erg = 0;

    if (z == NULL)
    {
        return erg;
    }

    while (*z)
    {
        erg += 1;
        z += 1;
    }

    return erg;
}

g64
bis_text_länge(BIS_text_t text)
{
    char* z = text.daten;
    g64 erg = 0;

    if (z == NULL)
    {
        return erg;
    }

    g64 byte_grenze = text.größe;
    if (byte_grenze > 0)
    {
        g64 versatz = 0;
        while (versatz < byte_grenze)
        {
            // Reines ASCII, der Regelfall: acht Zeichen auf einmal
            n64 acht = 0;
            while (byte_grenze - versatz >= (g64)sizeof(acht))
            {
                memcpy(&acht, z + versatz, sizeof(acht));
                if ((acht & 0x8080808080808080ULL) != 0)
                {
                    break;
                }
                erg += (g64)sizeof(acht);
                versatz += (g64)sizeof(acht);
            }
            if (versatz >= byte_grenze)
            {
                break;
            }
            g32 größe = bis_text_utf8_zeichen_größe(z + versatz);
            if (größe <= 0 || versatz + größe > byte_grenze)
            {
                größe = 1;
            }
            erg += 1;
            versatz += größe;
        }
        return erg;
    }

    while (*z)
    {
        g32 größe = bis_text_utf8_zeichen_größe(z);
        if (größe <= 0)
        {
            größe = 1;
        }
        else
        {
            // Nicht über ein eingebettetes '\0' hinausspringen
            for (g32 i = 1; i < größe; ++i)
            {
                if (z[i] == '\0')
                {
                    größe = i;
                    break;
                }
            }
        }
        erg += 1;
        z += größe;
    }

    return erg;
}

g32
bis_text_utf8_zeichen_größe(char* text)
{
    if (text == NULL)
    {
        return 0;
    }

    n8 b0 = (n8)text[0];

    if ((b0 & 0x80) == 0)
    {
        return 1;
    }
    else if ((b0 & 0xE0) == 0xC0)
    {
        return 2;
    }
    else if ((b0 & 0xF0) == 0xE0)
    {
        return 3;
    }
    else if ((b0 & 0xF8) == 0xF0)
    {
        return 4;
    }

    return 0;
}

g32
bis_text_utf8_dekodieren(BIS_text_t text, g8* daten)
{
    if (text.daten == NULL || text.größe <= 0)
    {
        if (daten != NULL)
        {
            *daten = 0;
        }
        return 0;
    }

    n8* bytes = (n8*)text.daten;
    g32 codepoint = 0xFFFD;
    g8 schritt = 1;

    if ((bytes[0] & 0x80) == 0)
    {
        schritt = 1;
        codepoint = bytes[0];
    }
    else if ((bytes[0] & 0xE0) == 0xC0 && text.größe >= 2 &&
             (bytes[1] & 0xC0) == 0x80)
    {
        g32 cp = ((g32)(bytes[0] & 0x1F) << 6) | (g32)(bytes[1] & 0x3F);
        if (cp >= 0x80)
        {
            schritt = 2;
            codepoint = cp;
        }
    }
    else if ((bytes[0] & 0xF0) == 0xE0 && text.größe >= 3 &&
             (bytes[1] & 0xC0) == 0x80 && (bytes[2] & 0xC0) == 0x80)
    {
        g32 cp = ((g32)(bytes[0] & 0x0F) << 12) | ((g32)(bytes[1] & 0x3F) << 6) | (g32)(bytes[2] & 0x3F);
        if (cp >= 0x800 && !(cp >= 0xD800 && cp <= 0xDFFF))
        {
            schritt = 3;
            codepoint = cp;
        }
    }
    else if ((bytes[0] & 0xF8) == 0xF0 && text.größe >= 4 &&
             (bytes[1] & 0xC0) == 0x80 && (bytes[2] & 0xC0) == 0x80 && (bytes[3] & 0xC0) == 0x80)
    {
        g32 cp = ((g32)(bytes[0] & 0x07) << 18) | ((g32)(bytes[1] & 0x3F) << 12) |
                 ((g32)(bytes[2] & 0x3F) << 6)  |  (g32)(bytes[3] & 0x3F);
        if (cp >= 0x10000 && cp <= 0x10FFFF)
        {
            schritt = 4;
            codepoint = cp;
        }
    }

    if (daten != NULL)
    {
        *daten = schritt;
    }

    return codepoint;
}

w32
bis_text_ist_gleich(BIS_text_t links, BIS_text_t rechts)
{
    if (links.größe != rechts.größe)
    {
        return false;
    }

    if (links.größe == 0)
    {
        return true;
    }

    if (links.daten == NULL && rechts.daten == NULL)
    {
        return true;
    }

    if (links.daten == NULL || rechts.daten == NULL)
    {
        return false;
    }

    return memcmp(links.daten, rechts.daten, (size_t)links.größe) == 0;
}

g32
bis_text_vergleichen(BIS_text_t links, BIS_text_t rechts)
{
    g64 gemeinsam = links.größe < rechts.größe ? links.größe : rechts.größe;
    int v = (gemeinsam > 0 && links.daten != NULL && rechts.daten != NULL)
        ? memcmp(links.daten, rechts.daten, (size_t)gemeinsam) : 0;
    if (v != 0)
    {
        return v < 0 ? -1 : 1;
    }
    return (links.größe > rechts.größe) - (links.größe < rechts.größe);
}

void
bis_text_ausgeben(BIS_text_t text, FILE* ausgabe)
{
    if (text.daten == NULL || text.größe <= 0)
    {
        return;
    }

    fprintf(ausgabe, "%.*s", (g32)text.größe, text.daten);
}
