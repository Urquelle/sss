#include "spf/lexer.h"
#include "spf/glied.h"

g32 spf_lexer_ziffern['g'] = {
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


SPF_lexer_t*
spf_lexer(BIS_speicher_t* speicher, BIS_text_t quelle, BIS_text_t inhalt)
{
    SPF_lexer_t* erg = speicher->Anfordern(speicher, sizeof(SPF_lexer_t));

    erg->index = 0;
    erg->quelle = quelle;
    erg->inhalt = inhalt;
    erg->diagnostik.meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));

    return erg;
}

BIS_Feld(SPF_glied_t)
spf_lexer_starten(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, g32 position)
{
    BIS_Feld(SPF_glied_t) erg = bis_feld_zgr(schöpfer->pspeicher, sizeof(SPF_glied_t));

    lexer->index = position;
    spf_schöpfer_lexen_begonnen(schöpfer, lexer->quelle);

    for (;;)
    {
        spf_lexer_leerzeichen_einlesen(lexer);
        SPF_zeichen_t z = spf_lexer_nächstes_zeichen(lexer, 0);
        if (!spf_lexer_glied_einlesen(schöpfer->pspeicher, lexer, &erg, z))
        {
            break;
        }
    }

    spf_schöpfer_lexen_beendet(schöpfer, lexer->quelle);

    return erg;
}

w32
spf_lexer_glied_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_feld_t* glieder, SPF_zeichen_t z)
{
    SPF_zeichen_t anfang = z;
    if (z.codepunkt == '\0')
    {
        spf_lexer_ende_einlesen(speicher, lexer, glieder, anfang);
        return 0;
    }

    else if (z.codepunkt == '@')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_KLAMMERAFFE, anfang);
    }

    else if (z.codepunkt == '.')
    {
        spf_lexer_punkt_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == ',')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_KOMMA, anfang);
    }

    else if (z.codepunkt == ':')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_DOPPELPUNKT, anfang);
    }

    else if (z.codepunkt == ';')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_STRICHPUNKT, anfang);
    }

    else if (z.codepunkt == '|')
    {
        spf_lexer_balken_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '(')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_RKLAMMER_AUF, anfang);
    }

    else if (z.codepunkt == ')')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_RKLAMMER_ZU, anfang);
    }

    else if (z.codepunkt == '[')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_EKLAMMER_AUF, anfang);
    }

    else if (z.codepunkt == ']')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_EKLAMMER_ZU, anfang);
    }

    else if (z.codepunkt == '{')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_GKLAMMER_AUF, anfang);
    }

    else if (z.codepunkt == '}')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_GKLAMMER_ZU, anfang);
    }

    else if (z.codepunkt == '+')
    {
        spf_lexer_plus_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '-')
    {
        spf_lexer_minus_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '*')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_STERN, anfang);
    }

    else if (z.codepunkt == '/')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_PISA, anfang);
    }

    else if (z.codepunkt == '#')
    {
        spf_lexer_raute_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '!')
    {
        spf_lexer_ausrufezeichen_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '%')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_PROZENT, anfang);
    }

    else if (z.codepunkt == '&')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_KAUFMANNSUND, anfang);
    }

    else if (z.codepunkt == '=')
    {
        spf_lexer_zuweisung_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '<')
    {
        spf_lexer_kleinerals_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '>')
    {
        spf_lexer_größerals_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == L'∨')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_LODER, anfang);
    }

    else if (z.codepunkt == L'∧')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_LUND, anfang);
    }

    else if (z.codepunkt == L'¬')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_NEGATION, anfang);
    }

    else if (z.codepunkt == L'≠')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_ILLEGAL, anfang);
    }

    // INFO: text
    else if (z.codepunkt == L'»' || z.codepunkt == '"')
    {
        spf_lexer_text_einlesen(speicher, lexer, glieder, anfang);
    }

    // INFO: bezeichner
    else if (spf_zeichen_ist_letter(z) || spf_zeichen_ist_emoji(z) || z.codepunkt == '_')
    {
        spf_lexer_bezeichner_einlesen(speicher, lexer, glieder, anfang);
    }

    // INFO: zahlen
    else if (spf_zeichen_ist_ziffer(z))
    {
        spf_lexer_zahl_einlesen(speicher, lexer, glieder, anfang);
    }
    else
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_ILLEGAL, anfang);
    }

    return 1;
}

void
spf_lexer_leerzeichen_einlesen(SPF_lexer_t* lexer)
{
    SPF_zeichen_t z = spf_lexer_nächstes_zeichen(lexer, 0);

    while (z.codepunkt == ' '  ||
           z.codepunkt == '\n' ||
           z.codepunkt == '\r' ||
           z.codepunkt == '\t')
    {
        z = spf_lexer_weiter(lexer, 1);
    }
}

SPF_zeichen_t
spf_lexer_nächstes_zeichen(SPF_lexer_t* lexer, g16 versatz)
{
    g32 byte_index = lexer->index + versatz;

    if (byte_index >= lexer->inhalt.größe || byte_index < 0)
    {
        return spf_zeichen_mit_daten(bis_text("\0"), byte_index, 1, lexer->quelle, lexer->inhalt);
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

    SPF_zeichen_t erg = spf_zeichen_mit_daten(
        bis_text(lexer->inhalt.daten + byte_index),
        byte_index,
        zeichen_länge,
        lexer->quelle,
        lexer->inhalt);

    return erg;
}

SPF_zeichen_t
spf_lexer_weiter(SPF_lexer_t *lexer, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        lexer->index += spf_lexer_nächstes_zeichen(lexer, 0).byte_länge;
    }

    return spf_lexer_nächstes_zeichen(lexer, 0);
}

void
spf_lexer_punkt_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '.')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_PUNKT_PUNKT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_PUNKT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_balken_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    Annahme(anfang.codepunkt == '|');

    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '>')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_DREIECK_RECHTS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_BALKEN, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void spf_lexer_plus_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    Annahme(anfang.codepunkt == '+');

    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_ZUWEISUNG_PLUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_PLUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void spf_lexer_minus_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '>')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_PFEIL, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_MINUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_raute_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    // INFO: kommentare
    if (z.codepunkt == '#')
    {
        z = spf_lexer_weiter(lexer, 1);

        g32 rekursion = 1;

        if (z.codepunkt == '(')
        {
            z = spf_lexer_weiter(lexer, 1);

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
                    spf_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                    spf_lexer_nächstes_zeichen(lexer, 2).codepunkt == ')')
                {
                    z = spf_lexer_weiter(lexer, 3);
                    rekursion--;
                }
                // Prüfen auf verschachtelte Kommentare
                else if (z.codepunkt == '#' &&
                        spf_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                        spf_lexer_nächstes_zeichen(lexer, 2).codepunkt == '(')
                {
                    z = spf_lexer_weiter(lexer, 3);
                    rekursion++;
                    goto wiederholung;
                }
                else if (z.codepunkt == '#' &&
                         spf_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                         spf_lexer_nächstes_zeichen(lexer, 2).codepunkt == '>')
                {
                    z = spf_lexer_weiter(lexer, 3);
                    // INFO: aktive zeile, die wir bis zeilenende als glieder einlesen wollen
                    // ##(
                    // ... das ist ein kommentar ...
                    // ##> diese zeile wird ausgeführt
                    // ... wieder ein kommentar
                    // ##)
                    while (z.codepunkt != '\0' && z.codepunkt != '\n' && z.codepunkt != '\r')
                    {
                        spf_lexer_glied_einlesen(speicher, lexer, glieder, z);
                        z = spf_lexer_weiter(lexer, 3);
                    }
                }
                else
                {
                    z = spf_lexer_weiter(lexer, 1);
                }
            }
        }
        else
        {
            // Einzeiliger Kommentar
            while (z.codepunkt != '\0' && z.codepunkt != '\n' && z.codepunkt != '\r')
            {
                z = spf_lexer_weiter(lexer, 1);
            }
        }
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_RAUTE, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_ausrufezeichen_einlesen(BIS_speicher_t *speicher, SPF_lexer_t *lexer, BIS_feld_t *glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_UNGLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_AUSRUFEZEICHEN, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_zuweisung_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_GLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '>')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_FOLGERUNG, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_ZUWEISUNG, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_kleinerals_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_KLEINER_GLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '|')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_DREIECK_LINKS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_KLEINER, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_größerals_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_GRÖẞER_GLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, -1));
        SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_GRÖẞER, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_text_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = anfang;

    n32 abschluss = z.codepunkt == L'»' ? L'«' : '"';
    g32 abschluss_versatz = z.codepunkt == L'»' ? -2 : -1;

    z = spf_lexer_weiter(lexer, 1);
    anfang = z; // INFO: um das initiale » nicht in der länge mitzuzählen
    SPF_zeichen_t ende = z;

    while (z.codepunkt != abschluss && z.codepunkt != '\0')
    {
        if (z.codepunkt == '\\')
        {
            z = spf_lexer_weiter(lexer, 1);
            if (z.codepunkt == '\0')
            {
                break;
            }
        }

        ende = z;
        z = spf_lexer_weiter(lexer, 1);
    }

    if (z.codepunkt == abschluss)
    {
        spf_lexer_weiter(lexer, 1);
    }

    // AUFGABE: hartkodierte -2 weil die '»' anführungszeichen aus 2 bytes bestehen. -1, falls text mit '"'
    // umgeben ist. aber eigentlich sollte die spf_lexer_nächstes_zeichen(lexer) funktion so implementiert
    // werden, dass sie mit negativem versatz umgehen kann und die angabe die anzahl der zeichen ist,
    // und nicht die anzahl der bytes; wir sollten einfach sagen können, dass wir das zeichen davor haben wollen.
    SPF_spanne_t spanne = spf_spanne_zeichen(
        anfang,
        spf_lexer_nächstes_zeichen(lexer, abschluss_versatz));

    SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_TEXT, spanne);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
spf_lexer_bezeichner_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = anfang;

    while (spf_zeichen_ist_letter(z)
    ||     spf_zeichen_ist_emoji(z)
    ||     spf_zeichen_ist_ziffer(z)
    ||     spf_zeichen_ist_zwj(z)
    ||     spf_zeichen_ist_kombo(z)
    ||     z.codepunkt == '_')
    {
        z = spf_lexer_weiter(lexer, 1);
    }

    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
    SPF_glied_t glied = spf_glied_bezeichner(speicher, spanne);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
spf_lexer_zahl_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    uint32_t wert = 0;
    SPF_zeichen_t z = anfang;
    SPF_zeichen_t ende = z;

    while (spf_zeichen_ist_ziffer(z))
    {
        if (z.codepunkt == '_')
        {
            z = spf_lexer_weiter(lexer, 1);
            continue;
        }

        wert *= 10;
        wert += spf_lexer_ziffern[z.codepunkt];

        ende = z;
        z = spf_lexer_weiter(lexer, 1);
    }

    if (z.codepunkt == 'b')
    {
        z = spf_lexer_weiter(lexer, 1);
        ende = z;
        n32 basis = wert;
        wert = 0;

        while (spf_zeichen_ist_letter(z) || spf_zeichen_ist_ziffer(z) || z.codepunkt == '_')
        {
            char aktuelles_zeichen = z.codepunkt;
            uint32_t ziffer_wert;

            if (aktuelles_zeichen >= '0' && aktuelles_zeichen <= '9')
            {
                ziffer_wert = spf_lexer_ziffern[(g32)aktuelles_zeichen];
            }
            else if (aktuelles_zeichen >= 'a' && aktuelles_zeichen <= 'f')
            {
                ziffer_wert = spf_lexer_ziffern[(g32)aktuelles_zeichen];
            }
            else if (aktuelles_zeichen >= 'A' && aktuelles_zeichen <= 'F')
            {
                ziffer_wert = spf_lexer_ziffern[(g32)aktuelles_zeichen];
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
            z = spf_lexer_weiter(lexer, 1);
        }

        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, ende);
        SPF_glied_t glied = spf_glied_ganzzahl(speicher, spanne, wert, basis);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == ',')
    {
        spf_lexer_weiter(lexer, 1);
        z = spf_lexer_nächstes_zeichen(lexer, 0);
        ende = z;

        d32 dezimalwert = wert;
        g32 faktor = 10;
        while (spf_zeichen_ist_ziffer(z) || z.codepunkt == '_')
        {
            if (z.codepunkt == '_')
            {
                z = spf_lexer_weiter(lexer, 1);
                continue;
            }

            dezimalwert += ((d32)spf_lexer_ziffern[z.codepunkt] / faktor);
            faktor *= 10;

            ende = z;
            z = spf_lexer_weiter(lexer, 1);
        }

        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, ende);
        SPF_glied_t glied = spf_glied_dezimalzahl(speicher, spanne, dezimalwert);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, ende);
        SPF_glied_t glied = spf_glied_ganzzahl(speicher, spanne, wert, 10);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_ende_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_weiter(lexer, 1));
    SPF_glied_t glied = spf_glied(speicher, SPF_GLIED_ENDE, spanne);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
spf_lexer_einfaches_glied_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, g32 art, SPF_zeichen_t anfang)
{
    spf_lexer_weiter(lexer, 1);
    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, anfang);
    SPF_glied_t glied = spf_glied(speicher, art, spanne);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

