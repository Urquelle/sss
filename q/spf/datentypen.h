#ifndef __SPF_DATENTYPEN_H__
#define __SPF_DATENTYPEN_H__

// INFO: einzige Quelle aller eingebauten Datentypen: I(Name, Art, Merkmale, Größe)
//       'm_nat' und 'm_ganz' stellt die verwendende Stelle bereit.
#define SPF_SYSTEM_DATENTYPEN(I)                                              \
    I(n8,      SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        1)  \
    I(n16,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        2)  \
    I(n32,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        4)  \
    I(n64,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        8)  \
    I(n128,    SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        16) \
    I(g8,      SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       1)  \
    I(g16,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       2)  \
    I(g32,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       4)  \
    I(g64,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       8)  \
    I(g128,    SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       16) \
    I(d32,     SPF_DATENTYP_ART_DEZIMAL_ZAHL, m_ganz,                       4)  \
    I(d64,     SPF_DATENTYP_ART_DEZIMAL_ZAHL, m_ganz,                       8)  \
    I(text,    SPF_DATENTYP_ART_TEXT,         SPF_DATENTYP_MERKMAL_INTRINSISCH, 16) \
    I(bool,    SPF_DATENTYP_ART_BOOL,         SPF_DATENTYP_MERKMAL_INTRINSISCH, 4)  \
    I(einheit, SPF_DATENTYP_ART_EINHEIT,      SPF_DATENTYP_MERKMAL_INTRINSISCH, 0)

#endif
