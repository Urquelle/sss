#include "spf/quelle.h"

SPF_quelle_t*
spf_quelle(BIS_speicher_t* speicher, BIS_text_t name, BIS_text_t inhalt)
{
    SPF_quelle_t* erg = spf_quelle_erstellen(speicher);
    if (erg != NULL)
    {
        *erg = (SPF_quelle_t){ .name = name, .inhalt = inhalt };
    }
    return erg;
}

SPF_quelle_t*
spf_quelle_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    return speicher->Anfordern(speicher, sizeof(SPF_quelle_t));
}

void
spf_quelle_init(BIS_speicher_t* speicher, SPF_quelle_t* quelle, n32 datei_id, BIS_text_t name, BIS_text_t inhalt)
{
    if (speicher == NULL || quelle == NULL)
    {
        return;
    }

    quelle->datei_id = datei_id;
    quelle->name = name;
    quelle->inhalt = inhalt;
    quelle->eingefügt = NULL;

    g32 zeilen = 1;
    if (inhalt.daten != NULL && inhalt.größe > 0)
    {
        for (g64 i = 0; i < inhalt.größe; ++i)
        {
            if (inhalt.daten[i] == '\n')
            {
                zeilen += 1;
            }
        }
    }

    quelle->zeilen_anfänge = speicher->Anfordern(speicher, (g64)zeilen * (g64)sizeof(g32));
    quelle->anzahl_zeilen = quelle->zeilen_anfänge != NULL ? zeilen : 0;

    if (quelle->zeilen_anfänge == NULL)
    {
        return;
    }

    g32 idx = 0;
    quelle->zeilen_anfänge[idx++] = 0;

    if (inhalt.daten != NULL && inhalt.größe > 0)
    {
        for (g64 i = 0; i < inhalt.größe; ++i)
        {
            if (inhalt.daten[i] == '\n' && idx < zeilen)
            {
                quelle->zeilen_anfänge[idx++] = (g32)(i + 1);
            }
        }
    }
}

static void
spf_quelle_spalten_berechnen(BIS_text_t inhalt, g32 zeilen_anfang, g32 ziel_versatz, g32* spalte_utf8, g32* spalte_utf16)
{
    g32 utf8 = 1;
    g32 utf16 = 1;

    if (inhalt.daten != NULL)
    {
        g32 pos = zeilen_anfang;
        while (pos < ziel_versatz && pos < (g32)inhalt.größe)
        {
            BIS_text_t slice = {
                .daten = inhalt.daten + pos,
                .größe = inhalt.größe - pos,
                .länge = 1,
            };
            g8 schritt = 1;
            g32 cp = bis_text_utf8_dekodieren(slice, &schritt);
            if (schritt <= 0)
            {
                schritt = 1;
            }
            utf8 += 1;
            utf16 += (cp > 0xFFFF) ? 2 : 1;
            pos += schritt;
        }
    }

    *spalte_utf8 = utf8;
    *spalte_utf16 = utf16;
}

static g32
spf_quelle_zeilen_ende_finden(BIS_text_t inhalt, g32 start_byte)
{
    if (inhalt.daten == NULL || start_byte >= (g32)inhalt.größe)
    {
        return start_byte;
    }

    g32 pos = start_byte;
    while (pos < (g32)inhalt.größe && inhalt.daten[pos] != '\n' && inhalt.daten[pos] != '\r')
    {
        pos += 1;
    }

    return pos;
}

SPF_quelle_position_t
spf_quelle_position(const SPF_quelle_t* quelle, g32 byte_versatz)
{
    SPF_quelle_position_t erg = { .zeile = 1, .spalte_utf8 = 1, .spalte_utf16 = 1 };
    if (quelle != NULL && quelle->zeilen_anfänge == NULL)
    {
        return spf_quelle_position_aus_text(quelle->inhalt, byte_versatz);
    }
    if (quelle == NULL || quelle->anzahl_zeilen <= 0)
    {
        return erg;
    }

    if (byte_versatz < 0)
    {
        byte_versatz = 0;
    }
    if (byte_versatz > (g32)quelle->inhalt.größe)
    {
        byte_versatz = (g32)quelle->inhalt.größe;
    }

    // Binäre Suche in zeilen_anfänge: O(log Z)
    g32 links = 0;
    g32 rechts = quelle->anzahl_zeilen - 1;
    while (links < rechts)
    {
        g32 mitte = links + ((rechts - links + 1) / 2);
        if (quelle->zeilen_anfänge[mitte] <= byte_versatz)
        {
            links = mitte;
        }
        else
        {
            rechts = mitte - 1;
        }
    }

    g32 zeilen_anfang = quelle->zeilen_anfänge[links];
    erg.zeile = links + 1;
    erg.zeilen_anfang_byte = zeilen_anfang;
    erg.zeilen_ende_byte = spf_quelle_zeilen_ende_finden(quelle->inhalt, zeilen_anfang);
    spf_quelle_spalten_berechnen(quelle->inhalt, zeilen_anfang, byte_versatz, &erg.spalte_utf8, &erg.spalte_utf16);

    return erg;
}

SPF_quelle_position_t
spf_quelle_position_aus_text(BIS_text_t inhalt, g32 byte_versatz)
{
    SPF_quelle_position_t erg = { .zeile = 1, .spalte_utf8 = 1, .spalte_utf16 = 1 };
    if (inhalt.daten == NULL || inhalt.größe <= 0)
    {
        return erg;
    }

    if (byte_versatz < 0)
    {
        byte_versatz = 0;
    }
    if (byte_versatz > (g32)inhalt.größe)
    {
        byte_versatz = (g32)inhalt.größe;
    }

    g32 zeile = 1;
    g32 zeilen_anfang = 0;
    for (g32 i = 0; i < byte_versatz; ++i)
    {
        if (inhalt.daten[i] == '\n')
        {
            zeile += 1;
            zeilen_anfang = i + 1;
        }
    }

    erg.zeile = zeile;
    erg.zeilen_anfang_byte = zeilen_anfang;
    erg.zeilen_ende_byte = spf_quelle_zeilen_ende_finden(inhalt, zeilen_anfang);
    spf_quelle_spalten_berechnen(inhalt, zeilen_anfang, byte_versatz, &erg.spalte_utf8, &erg.spalte_utf16);

    return erg;
}

BIS_text_t
spf_quelle_zeile(const SPF_quelle_t* quelle, g32 zeile)
{
    BIS_text_t leer = { .daten = "", .größe = 0, .länge = 0 };
    if (quelle == NULL || quelle->inhalt.daten == NULL ||
        quelle->zeilen_anfänge == NULL || zeile < 1 || zeile > quelle->anzahl_zeilen)
    {
        return leer;
    }

    g32 anfang = quelle->zeilen_anfänge[zeile - 1];
    g32 ende = spf_quelle_zeilen_ende_finden(quelle->inhalt, anfang);

    BIS_text_t erg = {
        .daten = quelle->inhalt.daten + anfang,
        .größe = ende - anfang,
        .länge = 0,
    };
    erg.länge = bis_text_länge(erg);
    return erg;
}

void
spf_quelle_zeiger_setzen(SPF_quelle_zeiger_t* zeiger, BIS_text_t inhalt, g32 byte_versatz, g32* zeile, g32* spalte)
{
    *zeile = 0;
    *spalte = 0;
    if (inhalt.daten == NULL || byte_versatz < 0 || byte_versatz > (g32)inhalt.größe)
    {
        return;
    }
    if (zeiger->daten != inhalt.daten || zeiger->zeile < 1)
    {
        *zeiger = (SPF_quelle_zeiger_t){ .daten = inhalt.daten, .zeile = 1 };
    }

    g32 pos = zeiger->versatz;
    for (; pos < byte_versatz; ++pos)
    {
        if (inhalt.daten[pos] == '\n')
        {
            zeiger->zeile += 1;
            zeiger->zeilen_anfang = pos + 1;
        }
    }
    if (byte_versatz < zeiger->zeilen_anfang)
    {
        for (pos = zeiger->zeilen_anfang; pos > byte_versatz; --pos)
        {
            zeiger->zeile -= inhalt.daten[pos - 1] == '\n' ? 1 : 0;
        }
        while (pos > 0 && inhalt.daten[pos - 1] != '\n')
        {
            pos -= 1;
        }
        zeiger->zeilen_anfang = pos;
    }
    zeiger->versatz = byte_versatz;

    *zeile = zeiger->zeile;
    *spalte = 1;
    for (g32 i = zeiger->zeilen_anfang; i < byte_versatz; ++i)
    {
        *spalte += ((n8)inhalt.daten[i] & 0xC0) != 0x80 ? 1 : 0;
    }
}
