#ifndef __SPF_SELBST_SCHEMA_H__
#define __SPF_SELBST_SCHEMA_H__

#include "bis/definitionen.h"

// Speicheraufbau der Schablonen und Varianten aus std/selbst.sss, vom Senker aus dem äußeren
// Programm gelesen. Werkbänke legen damit `*Selbst/Symbol` im VM-Speicher an, ohne feste Versätze.

typedef struct SPF_selbst_schema_t SPF_selbst_schema_t;
struct SPF_selbst_schema_t
{
    w32 gültig;

    // Selbst/Symbol
    g64 symbol_größe;
    g64 symbol_ausrichtung;
    g64 symbol_name;
    g64 symbol_größe_feld;
    g64 symbol_ausrichtung_feld;
    g64 symbol_marken;
    g64 symbol_kennzahl_größe;
    g64 symbol_kennzahl_vorzeichen;
    g64 symbol_methoden;
    g64 symbol_verträge;
    g64 symbol_art;

    // Selbst/Art (Variante)
    g64 art_größe;
    g32 art_tag_typ; // SPF_ir_typ_e
    g64 art_payload;
    g64 tag_ganzzahl;
    g64 tag_dezimalzahl;
    g64 tag_wahrheitswert;
    g64 tag_text;
    g64 tag_code;
    g64 tag_einheit;
    g64 tag_zeiger;
    g64 tag_feld;
    g64 tag_sicht;
    g64 tag_bündel;
    g64 tag_schablone;
    g64 tag_vereinigung;
    g64 tag_variante;
    g64 tag_routinentyp;
    g64 tag_routine;
    g64 tag_dyn;
    g64 tag_vertrag;
    g64 tag_platzhalter;
    g64 tag_modul;
    g64 tag_generisch;

    // Inline-Felder der Art-Varianten (ab art_payload)
    g64 art_ganzzahl_vorzeichen;
    g64 art_zeiger_ziel;
    g64 art_zeiger_mehrfach;
    g64 art_feld_element;
    g64 art_feld_länge;
    g64 art_sicht_element;
    g64 art_bündel_element;
    g64 art_bündel_länge;
    g64 art_bündel_maske;
    g64 art_dyn_vertrag;

    // Selbst/Methode
    g64 methode_größe;
    g64 methode_ausrichtung;
    g64 methode_name;
    g64 methode_signatur;
    g64 methode_vertrag;
    g64 methode_marken;

    // Selbst/Vertragsangaben
    g64 vertrag_größe;
    g64 vertrag_ausrichtung;
    g64 vertrag_methoden;
    g64 vertrag_typen;
    g64 vertrag_konstanten;
    g64 vertrag_oberverträge;

    // Selbst/Feldangabe
    g64 feld_größe;
    g64 feld_ausrichtung;
    g64 feld_name;
    g64 feld_typ;
    g64 feld_versatz;
    g64 feld_eingebettet;
    g64 feld_marken;

    // Selbst/Eintrag
    g64 eintrag_größe;
    g64 eintrag_ausrichtung;
    g64 eintrag_name;
    g64 eintrag_kennzahl;
    g64 eintrag_felder;
    g64 eintrag_marken;
    g64 eintrag_setzbar;
    g64 eintrag_anfang;

    // Selbst/Signatur
    g64 signatur_größe;
    g64 signatur_ausrichtung;
    g64 signatur_parameter;
    g64 signatur_ergebnisse;
    g64 signatur_variadisch;
    g64 signatur_fremd;

    // Selbst/Parameter
    g64 parameter_größe;
    g64 parameter_ausrichtung;
    g64 parameter_name;
    g64 parameter_typ;
    g64 parameter_marken;

    // Selbst/Ergebnis
    g64 ergebnis_größe;
    g64 ergebnis_ausrichtung;
    g64 ergebnis_name;
    g64 ergebnis_typ;
};

#endif
