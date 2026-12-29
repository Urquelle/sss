#include "spf/zeichen.h"

SPF_zeichen_t
spf_zeichen(void)
{
    SPF_zeichen_t erg = {0};

    return erg;
}

SPF_zeichen_t
spf_zeichen_kopie(SPF_zeichen_t original)
{
    SPF_zeichen_t erg = {0};

    erg.utf8       = original.utf8;
    erg.codepunkt  = original.codepunkt;
    erg.text       = original.text;
    erg.quelldatei = original.quelldatei;
    erg.versatz    = original.versatz;
    erg.byte_länge = original.byte_länge;

    return erg;
}

SPF_zeichen_t
spf_zeichen_mit_daten(BIS_text_t utf8, g32 versatz, g8 byte_länge, BIS_text_t quelldatei, BIS_text_t text)
{
    SPF_zeichen_t erg = {0};

    erg.utf8       = utf8;
    erg.text       = text;
    erg.quelldatei = quelldatei;
    erg.versatz    = versatz;
    erg.codepunkt  = bis_text_utf8_dekodieren(utf8, &byte_länge);
    erg.byte_länge = byte_länge;

    return erg;
}

w32
spf_zeichen_ist_ziffer(SPF_zeichen_t zeichen)
{
    w32 erg = zeichen.codepunkt >= '0' && zeichen.codepunkt <= '9';

    return erg;
}

w32
spf_zeichen_ist_ascii(SPF_zeichen_t zeichen)
{
    w32 erg = zeichen.codepunkt <= 0x7F;

    return erg;
}

w32
spf_zeichen_ist_letter(SPF_zeichen_t zeichen)
{
    // INFO: https://www.utf8-chartable.de

    // ASCII Buchstaben
    if (zeichen.codepunkt <= 0x7F)
    {
        w32 erg = (zeichen.codepunkt >= 'A' && zeichen.codepunkt <= 'Z') ||
                  (zeichen.codepunkt >= 'a' && zeichen.codepunkt <= 'z');

        return erg;
    }

    // Unicode Bereiche für Buchstaben

    // Lateinische Zeichen mit Akzenten/Umlaute (Latin-1 Supplement + Latin Extended-A)
    if ((zeichen.codepunkt >= 0xC0  && zeichen.codepunkt <= 0xFF) ||  // Latin-1 Supplement
        (zeichen.codepunkt >= 0x100 && zeichen.codepunkt <= 0x17F))  // Latin Extended-A
    {
        // Ausschließen von Sonderzeichen im Latin-1 Supplement
        if (zeichen.codepunkt == 0xD7 || zeichen.codepunkt == 0xF7)  // × ÷
        {
            return false;
        }

        return true;
    }

    // Weitere lateinische Erweiterungen (Latin Extended-B)
    if (zeichen.codepunkt >= 0x180 && zeichen.codepunkt <= 0x24F)
    {
        return true;
    }

    // Weitere lateinische Zeichen mit Akzenten (Latin Extended Additional), darunter das große ẞ
    if (zeichen.codepunkt >= 0x1E00 && zeichen.codepunkt <= 0x1EFF)
    {
        return true;
    }

    // IPA Erweiterungen
    if (zeichen.codepunkt >= 0x250 && zeichen.codepunkt <= 0x2AF)
    {
        return true;
    }

    // Griechisch
    if (zeichen.codepunkt >= 0x370 && zeichen.codepunkt <= 0x3FF)
    {
        // Ausschließen von griechischen Zahlen und Symbolen
        if ((zeichen.codepunkt >= 0x374 && zeichen.codepunkt <= 0x375) ||
            (zeichen.codepunkt >= 0x37E && zeichen.codepunkt <= 0x37F) ||
            (zeichen.codepunkt >= 0x384 && zeichen.codepunkt <= 0x385) ||
             zeichen.codepunkt == 0x387)
        {
            return false;
        }

        return true;
    }

    // Runen
    if (zeichen.codepunkt >= 0x16A0 && zeichen.codepunkt <= 0x16F8)
    {
        return true;
    }

    // Hiragana/Katakana
    if ((zeichen.codepunkt >= 0x3040 && zeichen.codepunkt <= 0x3096) ||
        (zeichen.codepunkt >= 0x3099 && zeichen.codepunkt <= 0x30FF))
    {
        return true;
    }

    // Kyrillisch
    if (zeichen.codepunkt >= 0x400 && zeichen.codepunkt <= 0x4FF)
    {
        return true;
    }

    // Armenisch
    if (zeichen.codepunkt >= 0x530 && zeichen.codepunkt <= 0x58F)
    {
        // Ausschließen von armenischen Zahlen und Symbolen
        if (zeichen.codepunkt < 0x531)
        {
            return false;
        }

        return true;
    }

    return false;
}

w32
spf_zeichen_ist_emoji(SPF_zeichen_t zeichen)
{
    if ((zeichen.codepunkt >= 0x1F600 && zeichen.codepunkt <= 0x1F64F) || // Emoticons
        (zeichen.codepunkt >= 0x1F300 && zeichen.codepunkt <= 0x1F5FF) || // Verschiedene Symbole
        (zeichen.codepunkt >= 0x1F900 && zeichen.codepunkt <= 0x1F9FF) || // Zusätzliche Symbole
        (zeichen.codepunkt >= 0x1F680 && zeichen.codepunkt <= 0x1F6C5) ||
        (zeichen.codepunkt >= 0x1FA70 && zeichen.codepunkt <= 0x1FAFF) || // Erweitertes Piktogramm
        (zeichen.codepunkt >= 0x2600  && zeichen.codepunkt <= 0x26FF)  || // Verschiedene Symbole
        (zeichen.codepunkt >= 0x2700  && zeichen.codepunkt <= 0x27BF))    // Dingbats
    {
        return true;
    }

    return false;
}

w32
spf_zeichen_ist_zwj(SPF_zeichen_t zeichen)
{
    w32 erg = zeichen.codepunkt == 0x200D;

    return erg;
}

w32
spf_zeichen_ist_kombo(SPF_zeichen_t zeichen)
{
    w32 erg =  (zeichen.codepunkt >= 0x0300 && zeichen.codepunkt <= 0x036F) ||
               (zeichen.codepunkt == 0x200D) ||
               (zeichen.codepunkt >= 0xFE00 && zeichen.codepunkt <= 0xFE0F);

    return erg;
}

w32
spf_zeichen_gleich(SPF_zeichen_t links, SPF_zeichen_t rechts)
{
    w32 erg = links.codepunkt == rechts.codepunkt;

    return erg;
}

