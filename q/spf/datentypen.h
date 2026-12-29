#ifndef __SPF_DATENTYPEN_H__
#define __SPF_DATENTYPEN_H__

// INFO: einzige Quelle aller eingebauten Datentypen: I(Name, Art, Merkmale, Größe)
//       'm_nat' und 'm_ganz' stellt die verwendende Stelle bereit.
#define SPF_SYSTEM_DATENTYPEN(I)                                              \
    I(N8,      SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        1)  \
    I(N16,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        2)  \
    I(N32,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        4)  \
    I(N64,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        8)  \
    I(N128,    SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,                        16) \
    I(G8,      SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       1)  \
    I(G16,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       2)  \
    I(G32,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       4)  \
    I(G64,     SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       8)  \
    I(G128,    SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz,                       16) \
    I(D32,     SPF_DATENTYP_ART_DEZIMAL_ZAHL, m_ganz,                       4)  \
    I(D64,     SPF_DATENTYP_ART_DEZIMAL_ZAHL, m_ganz,                       8)  \
    I(Text,    SPF_DATENTYP_ART_TEXT,         SPF_DATENTYP_MERKMAL_INTRINSISCH, 16) \
    I(Code,    SPF_DATENTYP_ART_CODE,         SPF_DATENTYP_MERKMAL_INTRINSISCH, 16) \
    I(Bool,    SPF_DATENTYP_ART_BOOL,         SPF_DATENTYP_MERKMAL_INTRINSISCH, 4)  \
    I(Einheit, SPF_DATENTYP_ART_EINHEIT,      SPF_DATENTYP_MERKMAL_INTRINSISCH, 0)

#endif
