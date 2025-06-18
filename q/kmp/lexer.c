#include "kmp/lexer.h"
#include "kmp/glied.h"

g32 kmp_lexer_ziffern['g'] = {
    ['0'] = 0,
    ['1'] = 1,
    ['2'] = 2,
    ['3'] = 3,
    ['4'] = 4,
    ['5'] = 5,
    ['6'] = 6,
    ['7'] = 7,
    ['8'] = 8,
    ['9'] = 9,
    ['A'] = 10,
    ['B'] = 11,
    ['C'] = 12,
    ['D'] = 13,
    ['E'] = 14,
    ['F'] = 15,
    ['a'] = 10,
    ['b'] = 11,
    ['c'] = 12,
    ['d'] = 13,
    ['e'] = 14,
    ['f'] = 15,
};


KMP_lexer_t*
kmp_lexer(BSS_speicher_t* speicher, BSS_text_t quelle, BSS_text_t inhalt)
{
    KMP_lexer_t* erg = speicher->anfordern(speicher, sizeof(KMP_lexer_t));

    erg->index = 0;
    erg->quelle = quelle;
    erg->inhalt = inhalt;

    return erg;
}

BSS_Feld(KMP_glied_t)
kmp_lexer_starten(BSS_speicher_t* speicher, KMP_lexer_t* lexer, g32 position)
{
    BSS_Feld(KMP_glied_t) erg = bss_feld_zgr(speicher, sizeof(KMP_glied_t));

    lexer->index = position;

    for (;;)
    {
        kmp_lexer_leerzeichen_einlesen(lexer);
        KMP_zeichen_t z = kmp_lexer_nächstes_zeichen(lexer, 0);
        KMP_zeichen_t anfang = z;

        if (z.codepunkt == '\0')
        {
            kmp_lexer_ende_einlesen(speicher, lexer, &erg, anfang);
            break;
        }

        else if (z.codepunkt == '@')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_KLAMMERAFFE, anfang);
        }

        else if (z.codepunkt == '.')
        {
            kmp_lexer_punkt_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == ',')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_KOMMA, anfang);
        }

        else if (z.codepunkt == ':')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_DOPPELPUNKT, anfang);
        }

        else if (z.codepunkt == ';')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_STRICHPUNKT, anfang);
        }

        else if (z.codepunkt == '|')
        {
            kmp_lexer_balken_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '(')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_RKLAMMER_AUF, anfang);
        }

        else if (z.codepunkt == ')')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_RKLAMMER_ZU, anfang);
        }

        else if (z.codepunkt == '[')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_EKLAMMER_AUF, anfang);
        }

        else if (z.codepunkt == ']')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_EKLAMMER_ZU, anfang);
        }

        else if (z.codepunkt == '{')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_GKLAMMER_AUF, anfang);
        }

        else if (z.codepunkt == '}')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_GKLAMMER_ZU, anfang);
        }

        else if (z.codepunkt == '+')
        {
            kmp_lexer_plus_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '-')
        {
            kmp_lexer_minus_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '*')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_STERN, anfang);
        }

        else if (z.codepunkt == '/')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_PISA, anfang);
        }

        else if (z.codepunkt == '#')
        {
            kmp_lexer_raute_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '!')
        {
            kmp_lexer_ausrufezeichen_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '%')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_PROZENT, anfang);
        }

        else if (z.codepunkt == '&')
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_KAUFMANNSUND, anfang);
        }

        else if (z.codepunkt == '=')
        {
            kmp_lexer_zuweisung_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '<')
        {
            kmp_lexer_kleinerals_einlesen(speicher, lexer, &erg, anfang);
        }

        else if (z.codepunkt == '>')
        {
            kmp_lexer_größerals_einlesen(speicher, lexer, &erg, anfang);
        }

        // INFO: text
        else if (z.codepunkt == L'»' || z.codepunkt == '"')
        {
            kmp_lexer_text_einlesen(speicher, lexer, &erg, anfang);
        }

        // INFO: bezeichner
        else if (kmp_zeichen_ist_letter(z) || kmp_zeichen_ist_emoji(z) || z.codepunkt == '_')
        {
            kmp_lexer_bezeichner_einlesen(speicher, lexer, &erg, anfang);
        }

        // INFO: zahlen
        else if (kmp_zeichen_ist_ziffer(z))
        {
            kmp_lexer_zahl_einlesen(speicher, lexer, &erg, anfang);
        }
        else
        {
            kmp_lexer_glied_einlesen(speicher, lexer, &erg, KMP_GLIED_ILLEGAL, anfang);
        }
    }

    return erg;
}

void
kmp_lexer_leerzeichen_einlesen(KMP_lexer_t* lexer)
{
    KMP_zeichen_t z = kmp_lexer_nächstes_zeichen(lexer, 0);

    while (z.codepunkt == ' '  ||
           z.codepunkt == '\n' ||
           z.codepunkt == '\r' ||
           z.codepunkt == '\t')
    {
        z = kmp_lexer_weiter(lexer, 1);
    }
}

KMP_zeichen_t
kmp_lexer_nächstes_zeichen(KMP_lexer_t* lexer, g16 versatz)
{
    g32 byte_index = lexer->index + versatz;

    if (byte_index >= lexer->inhalt.größe || byte_index < 0)
    {
        return kmp_zeichen_mit_daten(bss_text("\0"), byte_index, 1, lexer->quelle, lexer->inhalt);
    }

    n8* bytes = (n8*)(lexer->inhalt.daten + byte_index);
    n8 zeichen_länge = 1;

    if ((bytes[0] & 0x80) == 0)
    {
        zeichen_länge = 1;
    }
    else if ((bytes[0] & 0xE0) == 0xC0)
    {
        zeichen_länge = 2;
    }
    else if ((bytes[0] & 0xF0) == 0xE0)
    {
        zeichen_länge = 3;
    }
    else if ((bytes[0] & 0xF8) == 0xF0)
    {
        zeichen_länge = 4;
    }

    if (byte_index + zeichen_länge > (g32)lexer->inhalt.größe)
    {
        zeichen_länge = 1;
    }

    KMP_zeichen_t erg = kmp_zeichen_mit_daten(
        bss_text(lexer->inhalt.daten + byte_index),
        byte_index,
        zeichen_länge,
        lexer->quelle,
        lexer->inhalt);

    return erg;
}

KMP_zeichen_t
kmp_lexer_weiter(KMP_lexer_t *lexer, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        lexer->index += kmp_lexer_nächstes_zeichen(lexer, 0).byte_länge;
    }

    return kmp_lexer_nächstes_zeichen(lexer, 0);
}

void
kmp_lexer_punkt_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '.')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_PUNKT_PUNKT, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_PUNKT, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_balken_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '>')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_DREIECK_RECHTS, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_BALKEN, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void kmp_lexer_plus_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_ZUWEISUNG_PLUS, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_PLUS, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void kmp_lexer_minus_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '>')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_PFEIL, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_MINUS, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_raute_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    // INFO: kommentare
    if (z.codepunkt == '#')
    {
        z = kmp_lexer_weiter(lexer, 1);

        g32 rekursion = 1;

        if (z.codepunkt == '(')
        {
            z = kmp_lexer_weiter(lexer, 1);

wiederholung:
            while (rekursion)
            {
                // Prüfen auf Dateiende
                if (z.codepunkt == '\0')
                {
                    // Kommentar wurde nicht geschlossen - hier könnte ein Fehler ausgegeben werden
                    break;
                }

                // Prüfen, ob der Kommentar ordnungsgemäß geschlossen wird
                if (z.codepunkt == '#' &&
                        kmp_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                        kmp_lexer_nächstes_zeichen(lexer, 2).codepunkt == ')')
                {
                    z = kmp_lexer_weiter(lexer, 3);
                    rekursion--;
                }
                // Prüfen auf verschachtelte Kommentare
                else if (z.codepunkt == '#' &&
                        kmp_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                        kmp_lexer_nächstes_zeichen(lexer, 2).codepunkt == '(')
                {
                    z = kmp_lexer_weiter(lexer, 3);
                    rekursion++;
                    goto wiederholung;
                }
                else
                {
                    z = kmp_lexer_weiter(lexer, 1);
                }
            }
        }
        else
        {
            // Einzeiliger Kommentar
            while (z.codepunkt != '\0' && z.codepunkt != '\n' && z.codepunkt != '\r')
            {
                z = kmp_lexer_weiter(lexer, 1);
            }
        }
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_RAUTE, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_ausrufezeichen_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_UNGLEICH, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_AUSRUFEZEICHEN, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_zuweisung_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_GLEICH, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '>')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_FOLGERUNG, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_ZUWEISUNG, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_kleinerals_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_KLEINER_GLEICH, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '|')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_DREIECK_LINKS, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_KLEINER, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_größerals_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = kmp_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        kmp_lexer_weiter(lexer, 1);
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_GRÖẞER_GLEICH, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_nächstes_zeichen(lexer, -1));
        KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_GRÖẞER, spanne);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_text_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = anfang;

    n32 abschluss = z.codepunkt == L'»' ? L'«' : '"';
    g32 abschluss_versatz = z.codepunkt == L'»' ? -2 : -1;

    z = kmp_lexer_weiter(lexer, 1);
    anfang = z; // INFO: um das initiale » nicht in der länge mitzuzählen
    KMP_zeichen_t ende = z;

    while (z.codepunkt != abschluss)
    {
        if (z.codepunkt == '\\')
        {
            z = kmp_lexer_weiter(lexer, 1);
        }

        ende = z;
        z = kmp_lexer_weiter(lexer, 1);
    }

    if (z.codepunkt == abschluss)
    {
        kmp_lexer_weiter(lexer, 1);
    }

    // AUFGABE: hartkodierte -2 weil die '»' anführungszeichen aus 2 bytes bestehen. -1, falls text mit '"'
    // umgeben ist. aber eigentlich sollte die kmp_lexer_nächstes_zeichen(lexer) funktion so implementiert
    // werden, dass sie mit negativem versatz umgehen kann und die angabe die anzahl der zeichen ist,
    // und nicht die anzahl der bytes; wir sollten einfach sagen können, dass wir das zeichen davor haben wollen.
    KMP_spanne_t spanne = kmp_spanne_zeichen(
        anfang,
        kmp_lexer_nächstes_zeichen(lexer, abschluss_versatz));

    KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_TEXT, spanne);
    bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
kmp_lexer_bezeichner_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_zeichen_t z = anfang;

    while (kmp_zeichen_ist_letter(z) ||
           kmp_zeichen_ist_emoji(z)  ||
           kmp_zeichen_ist_ziffer(z) ||
           kmp_zeichen_ist_zwj(z)    ||
           kmp_zeichen_ist_kombo(z)  ||
           z.codepunkt == '_')
    {
        z = kmp_lexer_weiter(lexer, 1);
    }

    KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, z);
    KMP_glied_t glied = kmp_glied_bezeichner(speicher, spanne);
    bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
kmp_lexer_zahl_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    uint32_t wert = 0;
    KMP_zeichen_t z = anfang;
    KMP_zeichen_t ende = z;

    while (kmp_zeichen_ist_ziffer(z))
    {
        if (z.codepunkt == '_')
        {
            z = kmp_lexer_weiter(lexer, 1);
            continue;
        }

        wert *= 10;
        wert += kmp_lexer_ziffern[z.codepunkt];

        ende = z;
        z = kmp_lexer_weiter(lexer, 1);
    }

    if (z.codepunkt == 'b')
    {
        z = kmp_lexer_weiter(lexer, 1);
        ende = z;
        n32 basis = wert;
        wert = 0;

        while (kmp_zeichen_ist_letter(z) || kmp_zeichen_ist_ziffer(z) || z.codepunkt == '_')
        {
            char aktuelles_zeichen = z.codepunkt;
            uint32_t ziffer_wert;

            if (aktuelles_zeichen >= '0' && aktuelles_zeichen <= '9')
            {
                ziffer_wert = kmp_lexer_ziffern[(g32)aktuelles_zeichen];
            }
            else if (aktuelles_zeichen >= 'a' && aktuelles_zeichen <= 'f')
            {
                ziffer_wert = kmp_lexer_ziffern[(g32)aktuelles_zeichen];
            }
            else if (aktuelles_zeichen >= 'A' && aktuelles_zeichen <= 'F')
            {
                ziffer_wert = kmp_lexer_ziffern[(g32)aktuelles_zeichen];
            }
            else
            {
                break;
            }

            if (ziffer_wert >= basis)
            {
                break;
            }

            ende = z;
            wert *= basis;
            wert += ziffer_wert;
            z = kmp_lexer_weiter(lexer, 1);
        }

        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, ende);
        KMP_glied_t glied = kmp_glied_ganzzahl(speicher, spanne, wert, basis);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == ',')
    {
        kmp_lexer_weiter(lexer, 1);
        z = kmp_lexer_nächstes_zeichen(lexer, 0);
        ende = z;

        d32 dezimalwert = wert;
        g32 faktor = 10;
        while (kmp_zeichen_ist_ziffer(z) || z.codepunkt == '_')
        {
            if (z.codepunkt == '_')
            {
                continue;
            }

            dezimalwert += ((d32)kmp_lexer_ziffern[z.codepunkt] / faktor);
            faktor *= 10;

            ende = z;
            z = kmp_lexer_weiter(lexer, 1);
        }

        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, ende);
        KMP_glied_t glied = kmp_glied_dezimalzahl(speicher, spanne, dezimalwert);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, ende);
        KMP_glied_t glied = kmp_glied_ganzzahl(speicher, spanne, wert, 10);
        bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
kmp_lexer_ende_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, KMP_zeichen_t anfang)
{
    KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, kmp_lexer_weiter(lexer, 1));
    KMP_glied_t glied = kmp_glied(speicher, KMP_GLIED_ENDE, spanne);
    bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
kmp_lexer_glied_einlesen(BSS_speicher_t* speicher, KMP_lexer_t* lexer, BSS_Feld(KMP_glied_t)* glieder, g32 art, KMP_zeichen_t anfang)
{
    kmp_lexer_weiter(lexer, 1);
    KMP_spanne_t spanne = kmp_spanne_zeichen(anfang, anfang);
    KMP_glied_t glied = kmp_glied(speicher, art, spanne);
    bss_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

